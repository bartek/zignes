const std = @import("std");
const Atomic = std.atomic;
const AtomicOrder = std.builtin.AtomicOrder;
const Allocator = std.mem.Allocator;

const NES = @import("nes.zig").NES;
const FrameBuffer = @import("framebuffer.zig").FrameBuffer;
const Screen = @import("screen.zig").Screen;
const Button = @import("controller.zig").Button;
const Gamepad = @import("gamepad.zig").Gamepad;
const timing = @import("timing.zig");
const c = @cImport({
    // SDL_cpuinfo.h pulls in arm_neon.h, which zig 0.16's translate-c
    // can't parse (missing __mfp8 builtin). Disable until upstream fixes it.
    @cDefine("SDL_DISABLE_ARM_NEON_H", "1");
    @cInclude("SDL2/SDL.h");
});
const sample_rate = @import("apu.zig").sample_rate;

// run_thread is the emulator thread.
fn run_thread(
    io: std.Io,
    done: *Atomic.Value(bool),
    paused: *Atomic.Value(bool),
    nes: *NES,
    frame_buffer: *FrameBuffer,
    audio_device: c.SDL_AudioDeviceID,
) void {
    // cycles per frame / cycles per second = seconds per frame; * 1000 for milliseconds.
    const frame_ms: f64 = timing.cpu_cycles_per_frame / timing.cpu_hz * 1000.0; // ~16.64 ms
    var next_frame_ms: f64 = @floatFromInt(c.SDL_GetTicks());
    while (!done.load(AtomicOrder.unordered)) {
        if (paused.load(.unordered)) {
            c.SDL_Delay(1);
            continue;
        }

        const frame_done = nes.tick();
        if (frame_done) {
            // Game hasn't start changing things for next draw, so draw it locked,
            // ensuring main thread (SDL) isn't copying pixels while being written to.
            frame_buffer.mutex.lockUncancelable(io);
            nes.ppu.render(&frame_buffer.pixels);
            frame_buffer.mutex.unlock(io);

            const samples = nes.apu.takeSample();

            // negative number reponse means no audio. nothing we can do for the time
            // being so ignore. 0 = healthy
            _ = c.SDL_QueueAudio(audio_device, samples.ptr, @intCast(samples.len * @sizeOf(f32)));
            next_frame_ms += frame_ms;
            const now: f64 = @floatFromInt(c.SDL_GetTicks());
            if (now < next_frame_ms) {
                c.SDL_Delay(@intFromFloat(next_frame_ms - now));
            } else {
                next_frame_ms = now; // fell behind (e.g. after a pause): don't try to catch up
            }
        }
    }
}

pub fn main(init: std.process.Init) !void {
    const allocator = init.arena.allocator();
    const args = try init.minimal.args.toSlice(allocator);
    const rom_path = if (args.len >= 2) args[1] else {
        std.debug.print("usage: {s} <rom.nes>\n", .{args[0]});
        return error.MissingRomPath;
    };

    var nes: NES = undefined;
    try nes.loadROMFromFile(allocator, init.io, rom_path);
    defer nes.deinit(allocator);

    var screen = try Screen.init();
    defer screen.deinit();

    // Audio: Start the audio subsystem
    if (c.SDL_InitSubSystem(c.SDL_INIT_AUDIO) < 0) return error.SDLAudioInit;

    var want = std.mem.zeroes(c.SDL_AudioSpec);
    want.freq = @intFromFloat(sample_rate); // must match rate APU produces
    want.format = c.AUDIO_F32SYS; // 32 bit floats, same as APU.sample()
    want.channels = 1; // the NES is mono
    want.samples = 1024; // SDL's internal buffer size
    want.callback = null; // null = queue mode = we push samples with SDL_QueueAudio

    const audio_dev = c.SDL_OpenAudioDevice(null, 0, &want, null, 0);
    if (audio_dev == 0) return error.SDLAudioOpen;
    defer c.SDL_CloseAudioDevice(audio_dev);

    // Optional gamepad. If initialized successfully, sits beside the keyboard - both
    // work.
    var gamepad = Gamepad.init();
    defer gamepad.deinit();

    c.SDL_PauseAudioDevice(audio_dev, 0); // devices start paused, 0 = play

    var fb: FrameBuffer = .{};
    var done = Atomic.Value(bool).init(false);
    var paused = Atomic.Value(bool).init(false);

    const thread_nes = try std.Thread.spawn(.{}, run_thread, .{
        init.io,
        &done,
        &paused,
        &nes,
        &fb,
        audio_dev,
    });

    // Event loop - keep window open
    var quit = false;
    while (!quit) {
        var event: c.SDL_Event = undefined;
        while (c.SDL_PollEvent(&event) != 0) {
            switch (event.type) {
                c.SDL_QUIT => {
                    quit = true;
                    done.store(true, .monotonic);
                },
                c.SDL_KEYDOWN => {
                    const key = event.key.keysym.sym;
                    if (key == c.SDLK_SPACE) {
                        const current = paused.load(AtomicOrder.unordered);
                        paused.store(!current, AtomicOrder.monotonic);
                    } else if (key == c.SDLK_BACKSLASH) {
                        screen.toggleDebug();
                    } else if (mapKey(key)) |button| {
                        nes.controller.setButton(button, true);
                    }
                },
                c.SDL_KEYUP => {
                    const key = event.key.keysym.sym;
                    if (mapKey(key)) |button| {
                        nes.controller.setButton(button, false);
                    }
                },

                // Watch gamepad additions
                c.SDL_CONTROLLERDEVICEADDED => gamepad.open(event.cdevice.which),
                c.SDL_CONTROLLERDEVICEREMOVED => gamepad.remove(&nes.controller, event.cdevice.which),
                c.SDL_CONTROLLERBUTTONDOWN, c.SDL_CONTROLLERBUTTONUP => gamepad.onButton(
                    &nes.controller,
                    event.cbutton.which,
                    event.cbutton.button,
                    event.type == c.SDL_CONTROLLERBUTTONDOWN,
                ),
                c.SDL_CONTROLLERAXISMOTION => gamepad.onAxis(
                    &nes.controller,
                    event.caxis.which,
                    event.caxis.axis,
                    event.caxis.value,
                ),
                else => {},
            }
        }

        try screen.render(&nes, &fb, init.io);
        c.SDL_Delay(10);
    }

    done.store(true, .monotonic);
    thread_nes.join();

    // Block until thread_nes is done.
}

fn mapKey(key: c_int) ?Button {
    return switch (key) {
        c.SDLK_z => .B,
        c.SDLK_x => .A,
        c.SDLK_RETURN => .Start,
        c.SDLK_RSHIFT => .Select,
        c.SDLK_UP => .Up,
        c.SDLK_DOWN => .Down,
        c.SDLK_LEFT => .Left,
        c.SDLK_RIGHT => .Right,
        else => null,
    };
}
