const std = @import("std");
const controller_mod = @import("controller.zig");
const Button = controller_mod.Button;
const Controller = controller_mod.Controller;
const all_buttons = controller_mod.all_buttons;
const c = @cImport({
    // See main.zig: work around zig 0.16 translate-c choking on arm_neon.h.
    @cDefine("SDL_DISABLE_ARM_NEON_H", "1");
    @cInclude("SDL2/SDL.h");
});

// Each @cImport produces its own distinct types, so the public API below only
// takes plain integers pulled out of SDL events (no SDL types cross the boundary).

// Gamepad drives NES controller 1. Only one pad/player is currently supported in the
// emulator.
pub const Gamepad = struct {
    // handle is the opened SDL controller, null if none.
    handle: ?*c.SDL_GameController = null,
    // id is the instance id of handle, -1 if none.
    id: c.SDL_JoystickID = -1,
    // Direction the left stick is currently pressing on each axis (-1, 0, 1),
    // so we only touch buttons when it changes and don't fight the D-pad/keyboard.
    stick_x: i2 = 0,
    stick_y: i2 = 0,

    // 16,000 is about half a full tilt, high enough so resting thumbs and slight
    // variations don't register. Lower if control feels sluggish.
    const deadzone = 16000;

    // init the SDL's game controller subsystem. If it fails log a note and continue.
    pub fn init() Gamepad {
        if (c.SDL_InitSubSystem(c.SDL_INIT_GAMECONTROLLER) < 0) {
            std.debug.print("gamepad support unavailable: {s}\n", .{c.SDL_GetError()});
        }
        return .{};
    }

    pub fn deinit(self: *Gamepad) void {
        if (self.handle) |h| c.SDL_GameControllerClose(h);
        self.* = .{};
    }

    // open opens the device on device_index, which comes from event.cdevice.which
    pub fn open(self: *Gamepad, device_index: i32) void {
        if (self.handle != null) return; // already have device
        if (c.SDL_IsGameController(device_index) == c.SDL_FALSE) return;

        const handle = c.SDL_GameControllerOpen(device_index) orelse return;
        self.handle = handle;
        self.id = c.SDL_JoystickInstanceID(c.SDL_GameControllerGetJoystick(handle));
        const name = c.SDL_GameControllerName(handle);
        std.debug.print("gamepad connected: {s}\n", .{if (name != null) std.mem.span(name) else "unknown"});
    }

    pub fn remove(self: *Gamepad, controller: *Controller, instance_id: i32) void {
        if (instance_id != self.id) return;
        self.deinit();

        // Release everything so no button stays stuck down after unplugging.
        for (all_buttons) |button| controller.setButton(button, false);

        // Switch to the first other pad that's still connected, if any.
        var i: i32 = 0;
        while (i < c.SDL_NumJoysticks()) : (i += 1) {
            self.open(i);
            if (self.handle != null) break;
        }
    }

    // SDL_CONTROLLERBUTTONDOWN / UP.
    pub fn onButton(self: *Gamepad, controller: *Controller, instance_id: i32, button: u8, pressed: bool) void {
        if (instance_id != self.id) return;
        if (mapButton(button)) |b| controller.setButton(b, pressed);
    }

    // SDL_CONTROLLERAXISMOTION: the left stick acts as a D-pad.
    pub fn onAxis(self: *Gamepad, controller: *Controller, instance_id: i32, axis: u8, value: i16) void {
        if (instance_id != self.id) return;
        const dir: i2 = if (value < -deadzone) -1 else if (value > deadzone) 1 else 0;
        switch (axis) {
            c.SDL_CONTROLLER_AXIS_LEFTX => applyAxis(controller, &self.stick_x, dir, .Left, .Right),
            c.SDL_CONTROLLER_AXIS_LEFTY => applyAxis(controller, &self.stick_y, dir, .Up, .Down), // SDL: negative = up
            else => {},
        }
    }

    fn applyAxis(controller: *Controller, prev: *i2, dir: i2, neg: Button, pos: Button) void {
        if (dir == prev.*) return;
        // Release only what the stick itself was holding.
        if (prev.* == -1) controller.setButton(neg, false);
        if (prev.* == 1) controller.setButton(pos, false);
        if (dir == -1) controller.setButton(neg, true);
        if (dir == 1) controller.setButton(pos, true);
        prev.* = dir;
    }
};

// SDL uses Xbox-style names by position: A = bottom, B = right, X = left, Y = top.
// The NES pad has B on the left and A on the right, so map by position:
// bottom/left face buttons -> NES B, right/top -> NES A.
fn mapButton(button: u8) ?Button {
    return switch (button) {
        c.SDL_CONTROLLER_BUTTON_A, c.SDL_CONTROLLER_BUTTON_X => .B,
        c.SDL_CONTROLLER_BUTTON_B, c.SDL_CONTROLLER_BUTTON_Y => .A,
        c.SDL_CONTROLLER_BUTTON_BACK => .Select,
        c.SDL_CONTROLLER_BUTTON_START => .Start,
        c.SDL_CONTROLLER_BUTTON_DPAD_UP => .Up,
        c.SDL_CONTROLLER_BUTTON_DPAD_DOWN => .Down,
        c.SDL_CONTROLLER_BUTTON_DPAD_LEFT => .Left,
        c.SDL_CONTROLLER_BUTTON_DPAD_RIGHT => .Right,
        else => null,
    };
}
