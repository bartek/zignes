const std = @import("std");

// FrameBuffer passes finished frames from the emulator thread to the main thread. Lock
// mutex before touching pixels.
pub const FrameBuffer = struct {
    mutex: std.Io.Mutex = .init,
    pixels: [256 * 240 * 4]u8 = @splat(0),
};
