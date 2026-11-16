const std = @import("std");
const c = @cImport({
    @cDefine("SDL_DISABLE_ARM_NEON_H", "1");
    @cInclude("SDL2/SDL.h");
    @cInclude("SDL2/SDL_ttf.h");
});

const NES = @import("nes.zig").NES;
const FrameBuffer = @import("framebuffer.zig").FrameBuffer;
const ppu_mod = @import("ppu.zig");
const PPU = ppu_mod.PPU;
const VramAddr = ppu_mod.VramAddr;

// The game is drawn 3x scaled (768x720). The debug pane sits to its right.
//
// All sizes here are in window points, not pixels. On a Retina display one point is 2x2
// pixels. SDL_RenderSetScale (see init) maps points onto pixels for us.
const game_scale = 3;
const game_w = 256 * game_scale;
const game_h = 240 * game_scale;

// Debug pane is two text columns, sized in characters so the pane follows the font
// size. Pane width is computed from the measured character width in init.
const font_pt = 12;
const col_a_chars = 38;
const col_b_chars = 37;
const margin: f32 = 10;
const col_gap: f32 = 16;
const section_gap: f32 = 8;
const write_log_rows = 24;

const white = c.SDL_Color{ .r = 230, .g = 230, .b = 230, .a = 255 };
const yellow = c.SDL_Color{ .r = 255, .g = 210, .b = 90, .a = 255 };

// FrameStats tracks how emulated frames line up with the frames we present.
//
// The emulator thread and the render loop run independently. Ideally each presented
// frame shows exactly one new emulated frame. A "dup" means we presented the same
// emulated frame twice. "skipped" means emulated frames were never shown. Either one
// shows up as stutter.
const FrameStats = struct {
    const Window = struct {
        presented: u32 = 0,
        dup: u32 = 0,
        skipped: u64 = 0,
        emu_frames: u64 = 0,
        render_ms_total: f64 = 0,
        render_ms_worst: f64 = 0,
    };

    last_frame: u64 = 0,
    window_start_ms: u32 = 0,
    window_start_frame: u64 = 0,
    acc: Window = .{}, // accumulating for the current second
    last: Window = .{}, // results for the last complete second (what we display)

    fn record(self: *FrameStats, frame: u64, render_ms: f64) void {
        self.acc.presented += 1;
        if (frame == self.last_frame) {
            self.acc.dup += 1;
        } else if (frame > self.last_frame + 1) {
            self.acc.skipped += frame - self.last_frame - 1;
        }
        self.last_frame = frame;
        self.acc.render_ms_total += render_ms;
        self.acc.render_ms_worst = @max(self.acc.render_ms_worst, render_ms);

        const now = c.SDL_GetTicks();
        if (now -% self.window_start_ms >= 1000) {
            self.acc.emu_frames = frame -| self.window_start_frame;
            self.last = self.acc;
            self.acc = .{};
            self.window_start_ms = now;
            self.window_start_frame = frame;
        }
    }
};

// Screen is the screen handling module using SDL2
pub const Screen = struct {
    window: *c.SDL_Window,
    renderer: *c.SDL_Renderer,
    texture: *c.SDL_Texture,
    font: *c.TTF_Font,

    // Pixels per point. 2 on Retina, 1 otherwise. The font is loaded at
    // font_pt * dpi_scale so text is rasterised at the display's real resolution.
    dpi_scale: f32,
    char_w: f32, // width of one monospace character, in points
    debug_w: c_int, // width of the debug pane, in points

    debug_visible: bool = true,
    stats: FrameStats = .{},

    pub fn init() !Screen {
        if (c.SDL_Init(c.SDL_INIT_VIDEO) < 0) {
            std.debug.print("SDL initialization failed: {s}\n", .{c.SDL_GetError()});
            return error.SDLInitFailed;
        }

        if (c.TTF_Init() < 0) {
            std.debug.print("SDL_ttf initialization failed: {s}\n", .{c.SDL_GetError()});
            return error.TTFInitFailed;
        }

        // Start hidden at game size. The pane width depends on the font, and the font
        // depends on the display's pixel density, which we can only query once the
        // window and renderer exist. So, resize and show the window at the end of init.
        const window = c.SDL_CreateWindow(
            "zignes",
            c.SDL_WINDOWPOS_CENTERED,
            c.SDL_WINDOWPOS_CENTERED,
            game_w,
            game_h,
            c.SDL_WINDOW_HIDDEN | c.SDL_WINDOW_ALLOW_HIGHDPI,
        ) orelse {
            std.debug.print("Failed to create window: {s}\n", .{c.SDL_GetError()});
            return error.WindowCreationFailed;
        };

        const renderer = c.SDL_CreateRenderer(window, -1, c.SDL_RENDERER_ACCELERATED) orelse {
            std.debug.print("Failed to create renderer: {s}\n", .{c.SDL_GetError()});
            c.SDL_DestroyWindow(window);
            return error.RendererCreationFailed;
        };

        // With ALLOW_HIGHDPI the renderer's output is in physical pixels (e.g. 2x the
        // window size on Retina). Scaling the renderer lets us keep drawing in points.
        var out_w: c_int = 0;
        var out_h: c_int = 0;
        _ = c.SDL_GetRendererOutputSize(renderer, &out_w, &out_h);
        const dpi_scale: f32 = @as(f32, @floatFromInt(out_w)) / @as(f32, game_w);
        _ = c.SDL_RenderSetScale(renderer, dpi_scale, dpi_scale);

        const texture = c.SDL_CreateTexture(
            renderer,
            c.SDL_PIXELFORMAT_ABGR8888,
            c.SDL_TEXTUREACCESS_STREAMING,
            256,
            240,
        ) orelse {
            std.debug.print("Failed to create texture: {s}\n", .{c.SDL_GetError()});
            c.SDL_DestroyRenderer(renderer);
            c.SDL_DestroyWindow(window);
            return error.TextureCreationFailed;
        };

        const font_px: c_int = @intFromFloat(@round(font_pt * dpi_scale));
        const font = c.TTF_OpenFont("/System/Library/Fonts/Menlo.ttc", font_px) orelse {
            std.debug.print("Failed to load font: {s}\n", .{c.SDL_GetError()});
            c.SDL_DestroyTexture(texture);
            c.SDL_DestroyRenderer(renderer);
            c.SDL_DestroyWindow(window);
            return error.FontLoadFailed;
        };

        // Menlo is monospace, so one glyph's width gives us the column widths.
        var glyph_w: c_int = 0;
        _ = c.TTF_SizeText(font, "0", &glyph_w, null);
        const char_w = @as(f32, @floatFromInt(glyph_w)) / dpi_scale;
        const debug_w: c_int = @intFromFloat(@ceil(
            margin + col_a_chars * char_w + col_gap + col_b_chars * char_w + margin,
        ));

        c.SDL_SetWindowSize(window, game_w + debug_w, game_h);
        c.SDL_SetWindowPosition(window, c.SDL_WINDOWPOS_CENTERED, c.SDL_WINDOWPOS_CENTERED);
        c.SDL_ShowWindow(window);

        return Screen{
            .window = window,
            .renderer = renderer,
            .texture = texture,
            .font = font,
            .dpi_scale = dpi_scale,
            .char_w = char_w,
            .debug_w = debug_w,
        };
    }

    pub fn deinit(self: *Screen) void {
        c.TTF_CloseFont(self.font);
        c.SDL_DestroyTexture(self.texture);
        c.SDL_DestroyRenderer(self.renderer);
        c.SDL_DestroyWindow(self.window);
        c.TTF_Quit();
        c.SDL_Quit();
    }

    // toggleDebug shows or hides the debug pane and resizes the window to fit.
    pub fn toggleDebug(self: *Screen) void {
        self.debug_visible = !self.debug_visible;
        const w: c_int = if (self.debug_visible) game_w + self.debug_w else game_w;
        c.SDL_SetWindowSize(self.window, w, game_h);
    }

    // Render the PPU buffer to the screen
    pub fn render(self: *Screen, nes: *NES, fb: *FrameBuffer, io: std.Io) !void {
        const start = c.SDL_GetPerformanceCounter();
        // Grab the emulated frame we're about to show, before drawing it. Used for stats
        const frame = nes.ppu.frame;

        _ = c.SDL_SetRenderDrawColor(self.renderer, 0, 0, 0, 255);
        _ = c.SDL_RenderClear(self.renderer);

        self.renderGameArea(fb, io);
        if (self.debug_visible) try self.renderDebugArea(nes);

        c.SDL_RenderPresent(self.renderer);

        const elapsed = c.SDL_GetPerformanceCounter() - start;
        const ms = @as(f64, @floatFromInt(elapsed)) * 1000.0 /
            @as(f64, @floatFromInt(c.SDL_GetPerformanceFrequency()));
        self.stats.record(frame, ms);
    }

    fn renderGameArea(self: *Screen, fb: *FrameBuffer, io: std.Io) void {
        // Copy latest finished frame into texture. Locked to ensure emulator thread can't
        // draw the next frame into pixels halfway through copy
        fb.mutex.lockUncancelable(io);
        var pixels: [*]u8 = undefined;
        var pitch: i32 = undefined;
        if (c.SDL_LockTexture(self.texture, null, @ptrCast(&pixels), &pitch) == 0) {
            @memcpy(pixels[0..fb.pixels.len], &fb.pixels);
            c.SDL_UnlockTexture(self.texture);
        }
        fb.mutex.unlock(io);

        // Render texture scaled up to fill the game area
        var rect: c.SDL_Rect = .{ .x = 0, .y = 0, .w = game_w, .h = game_h };
        _ = c.SDL_RenderCopy(self.renderer, self.texture, null, &rect);
    }

    // renderDebugArea draws the debug pane. Each section is formatted into a text block
    // and drawn as a single texture (one TTF render per section, not one per line).
    //
    // Column A: timing, CPU, PPU registers, palette
    // Column B: recent PPU register writes, sprites
    fn renderDebugArea(self: *Screen, nes: *NES) !void {
        const ppu = &nes.ppu;
        const cpu = &nes.cpu;
        var buf: [2048]u8 = undefined;
        const col_a_x: f32 = game_w + margin;
        const col_b_x: f32 = col_a_x + col_a_chars * self.char_w + col_gap;

        // Column A
        var y: f32 = margin;

        {
            const s = self.stats.last;
            const avg = if (s.presented > 0) s.render_ms_total / @as(f64, @floatFromInt(s.presented)) else 0;
            var w: std.Io.Writer = .fixed(&buf);
            try w.print("emu {d:>3} fps   shown {d:>3}/s\n", .{ s.emu_frames, s.presented });
            try w.print("dup {d:>3}       skipped {d:>3}\n", .{ s.dup, s.skipped });
            try w.print("render {d:.1}ms avg  {d:.1}ms worst", .{ avg, s.render_ms_worst });
            y = try self.section("TIMING (last second)", try finish(&w), col_a_x, y);
        }

        {
            var w: std.Io.Writer = .fixed(&buf);
            try w.print("PC {X:0>4}  A {X:0>2}  X {X:0>2}  Y {X:0>2}  SP {X:0>2}\n", .{ cpu.PC, cpu.A, cpu.X, cpu.Y, cpu.SP });
            try w.print("P  {X:0>2}  {s}  cyc {d}", .{ @as(u8, @bitCast(cpu.P)), &flagString(cpu.P), cpu.Cycles });
            y = try self.section("CPU", try finish(&w), col_a_x, y);
        }

        {
            const ctrl = ppu.ppu_ctrl;
            const mask = ppu.ppu_mask;
            const stat = ppu.ppu_status;
            const t = ppu.t;
            // Scroll position the next frame will start from, in pixels across the
            // 512x480 four-nametable space.
            // ref: https://www.nesdev.org/wiki/PPU_scrolling
            const scroll_x = @as(u32, t.nametable & 1) * 256 + @as(u32, t.coarse_x) * 8 + ppu.x;
            const scroll_y = @as(u32, t.nametable >> 1) * 240 + @as(u32, t.coarse_y) * 8 + t.fine_y;

            var w: std.Io.Writer = .fixed(&buf);
            try w.print("frame {d}\n", .{ppu.frame});
            try w.print("sampled @ line {d:>3} dot {d:>3}\n", .{ ppu.scanline, ppu.cycle });
            try w.print("CTRL {X:0>2}  nmi {d}  inc {d:>2}  nt {d}  {s}\n", .{
                @as(u8, @bitCast(ctrl)),
                ctrl.nmi_enable,
                @as(u8, if (ctrl.vram_increment == 1) 32 else 1),
                ctrl.nametable,
                if (ctrl.sprite_size == 1) "8x16" else "8x8",
            });
            try w.print("         bg ${X:0>4}  spr ${X:0>4}\n", .{
                @as(u16, ctrl.background_pattern) * 0x1000,
                @as(u16, ctrl.sprite_pattern) * 0x1000,
            });
            try w.print("MASK {X:0>2}  bg {d}  spr {d}  left {d}/{d}\n", .{
                @as(u8, @bitCast(mask)),
                mask.show_background,
                mask.show_sprites,
                mask.show_background_left,
                mask.show_sprites_left,
            });
            try w.print("STAT {X:0>2}  vbl {d}  spr0 {d}  ovf {d}\n", .{
                @as(u8, @bitCast(stat)),
                stat.vblank_started,
                stat.sprite_zero_hit,
                stat.sprite_overflow,
            });
            try printLoopy(&w, "t", t);
            try printLoopy(&w, "v", ppu.v);
            try w.print("x {d}  w {d}  mirroring {s}\n", .{ ppu.x, ppu.w, @tagName(ppu.cart.mirroring()) });
            try w.print("scroll (from t)  x {d:>3}  y {d:>3}", .{ scroll_x, scroll_y });
            y = try self.section("PPU", try finish(&w), col_a_x, y);
        }

        y = try self.drawText("PALETTE", col_a_x, y, yellow);
        y = try self.drawPalette(ppu, col_a_x, y + 2);

        // Column B
        y = margin;

        {
            const count = ppu.reg_write_count;
            const n = @min(count, write_log_rows);

            var w: std.Io.Writer = .fixed(&buf);
            try w.print(" frame line dot reg     val\n", .{});
            for (0..n) |i| {
                const e = ppu.reg_write_log[(count - 1 - i) % ppu_mod.reg_write_log_len];
                // $2005/$2006 are written in pairs. .1/.2 shows which half of the pair
                var reg_buf: [8]u8 = undefined;
                const reg = if (e.reg == 5 or e.reg == 6)
                    try std.fmt.bufPrint(&reg_buf, "$200{d}.{d}", .{ e.reg, @as(u8, e.latch) + 1 })
                else
                    try std.fmt.bufPrint(&reg_buf, "$200{d}  ", .{e.reg});
                // Visible scanlines are 0-239. Writes there change the picture mid-frame
                // (e.g. a status bar split).
                // ref: https://www.nesdev.org/wiki/PPU_rendering
                const mark: u8 = if (e.scanline < 240) '*' else ' ';
                try w.print("{d:>6} {d:>4} {d:>3} {s} {X:0>2} {c}\n", .{
                    e.frame % 1_000_000, e.scanline, e.cycle, reg, e.val, mark,
                });
            }
            try w.print("* = written during visible scanlines", .{});
            y = try self.section("PPU REG WRITES (newest first)", try finish(&w), col_b_x, y);
        }

        {
            var w: std.Io.Writer = .fixed(&buf);
            try w.print(" #   x   y  tile attr", .{});
            for (0..8) |i| {
                const o = ppu.oam[i * 4 ..][0..4];
                try w.print("\n{d:>2} {d:>3} {d:>3}   {X:0>2}   {X:0>2}", .{ i, o[3], o[0], o[1], o[2] });
            }
            y = try self.section("SPRITES (first 8 of OAM)", try finish(&w), col_b_x, y);
        }
    }

    // section draws a yellow title with a white body underneath. Returns the y for the
    // next section.
    fn section(self: *Screen, title: [:0]const u8, body: [:0]const u8, x: f32, y: f32) !f32 {
        var next = try self.drawText(title, x, y, yellow);
        next = try self.drawText(body, x, next, white);
        return next + section_gap;
    }

    // drawPalette draws the 32 palette RAM entries as colour swatches. Background
    // palettes on the first row, sprite palettes on the second, with a gap between each
    // of the four palettes.
    fn drawPalette(self: *Screen, ppu: *const PPU, x: f32, y: f32) !f32 {
        // Sized to fit within column A (4 chars of label + 16 swatches + 3 group gaps)
        const size: f32 = 12;
        const step: f32 = 14;
        const group_gap: f32 = 4;
        const label_w = 4 * self.char_w;

        var row_y = y;
        for ([_][:0]const u8{ "bg", "spr" }, 0..) |label, row| {
            _ = try self.drawText(label, x, row_y, white);
            for (0..16) |col| {
                var idx = row * 16 + col;
                // $3F10/$3F14/$3F18/$3F1C mirror $3F00/$3F04/$3F08/$3F0C
                // ref: https://www.nesdev.org/wiki/PPU_palettes
                if (idx >= 16 and idx % 4 == 0) idx -= 16;
                const rgb = ppu_mod.nes_palette[ppu.palette[idx] & 0x3F];
                _ = c.SDL_SetRenderDrawColor(self.renderer, rgb[0], rgb[1], rgb[2], 255);
                var rect: c.SDL_FRect = .{
                    .x = x + label_w + @as(f32, @floatFromInt(col)) * step + @as(f32, @floatFromInt(col / 4)) * group_gap,
                    .y = row_y,
                    .w = size,
                    .h = size,
                };
                _ = c.SDL_RenderFillRectF(self.renderer, &rect);
            }
            row_y += step + 2;
        }
        return row_y + section_gap;
    }

    // drawText draws text (can be multi-line) at x,y and returns the y just below it.
    fn drawText(self: *Screen, text: [:0]const u8, x: f32, y: f32, color: c.SDL_Color) !f32 {
        if (text.len == 0) return y;

        // Blended is anti-aliased. wrapLength 0 means only break on newlines
        const surface = c.TTF_RenderText_Blended_Wrapped(self.font, text.ptr, color, 0) orelse {
            std.debug.print("Failed to render text: {s}\n", .{c.SDL_GetError()});
            return error.TextRenderFailed;
        };
        defer c.SDL_FreeSurface(surface);

        const texture = c.SDL_CreateTextureFromSurface(self.renderer, surface) orelse {
            std.debug.print("Failed to create texture from surface: {s}\n", .{c.SDL_GetError()});
            return error.TextureCreationFailed;
        };
        defer c.SDL_DestroyTexture(texture);

        // The surface is in pixels (font is loaded at dpi_scale), so convert back to
        // points
        const w = @as(f32, @floatFromInt(surface.*.w)) / self.dpi_scale;
        const h = @as(f32, @floatFromInt(surface.*.h)) / self.dpi_scale;
        var rect: c.SDL_FRect = .{ .x = x, .y = y, .w = w, .h = h };
        _ = c.SDL_RenderCopyF(self.renderer, texture, null, &rect);
        return y + h;
    }
};

// finish null-terminates what was written to a fixed writer and returns it.
fn finish(w: *std.Io.Writer) ![:0]const u8 {
    try w.writeByte(0);
    const b = w.buffered();
    return b[0 .. b.len - 1 :0];
}

// printLoopy prints a loopy register (v or t) as its raw value plus decoded fields.
fn printLoopy(w: *std.Io.Writer, name: []const u8, r: VramAddr) !void {
    try w.print("{s} {X:0>4}  nt {d}  cx {d:>2}  cy {d:>2}  fy {d}\n", .{
        name, @as(u15, @bitCast(r)), r.nametable, r.coarse_x, r.coarse_y, r.fine_y,
    });
}

// flagString returns "NV-BDIZC" with set flags in upper case and clear flags in lower
// case.
fn flagString(p: anytype) [8]u8 {
    const bits: u8 = @bitCast(p);
    const names = "NVUBDIZC";
    var out: [8]u8 = undefined;
    for (0..8) |i| {
        const set = (bits >> @intCast(7 - i)) & 1 == 1;
        out[i] = if (i == 2) '-' else if (set) names[i] else std.ascii.toLower(names[i]);
    }
    return out;
}
