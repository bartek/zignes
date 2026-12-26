const std = @import("std");
const Cartridge = @import("cartridge.zig").Cartridge;
const T = std.testing;

pub const Mirroring = enum { horizontal, vertical };

// Mapper:
//
// The bus routes mapper reads to be between $8000 and $FFFFF
//
// Every mapper read follows a pattern, each Bank section on nesdev gives us the values to
// plug in:
//
// index = bank_number * bank_size + (addr - window_start)
//
// Every time the PPU reads graphics ($0000-$1FFFF) it goes through cart.chrRead, which
// sends to Mapper.chrRead
//
// Identifying Mapper for ROM:
//
// To identify what mapper a game uses, we can inspect the ROM
//
// xxd -l 16 game.nes
//
// Obtains the 16-byte iNES header. The mapper is split across two bytes:
//
// Byte 6, upper nibble: the low 4 bits of the mapper number
// Byte 7, upper nibble: the high 4 bits of the mapper number
//
// Example (output from xxd clipped):
//
// 00000000: 4e45 531a 0800 1200 .....
//
// Here byte 6 = 0x12 and byte 7 = 0x00 so
//
//  byte7           byte6
// (0x00 & 0xF0) | (0x12 >> 4) = 0x00 | 0x01 = 1 -> MMC1
//
// ---

pub const MMC1 = struct {
    // Control, internal $8000-$9FFF
    const Control = packed struct(u5) {
        // nametable arrangement
        mirroring: u2 = 0,
        // prg-rom bank mode ("all versions of the MMC1 seem to reliably power on in the
        // last bank")
        prg_mode: u2 = 3,
        chr_bank_mode: bool = false,
    };

    // serial shift register collects the 5 incoming bits
    shift: u8 = 0,
    // how many bits have been collected so far
    count: u3 = 0,

    // Registers. Each is defined as 4bit0, meaning it's 5 bits wide (bits 4 down to 0).
    // "Internal" means the CPU can't address these registers directly, they are only
    // filled through the 5-write sequence.
    control: Control = .{},
    chr_bank_0: u8 = 0, // $A000-$BFFF
    chr_bank_1: u8 = 1, // $C000-$DFFF
    prg_bank: u8 = 0, // $E000-$FFFF

    // Bank sizes, from the wiki's "Banks" section:
    //   CPU $8000-$BFFF: 16 KiB PRG-ROM bank
    //   PPU $0000-$0FFF:  4 KiB CHR bank
    const prg_bank_size = 16 * 1024; // 0x4000
    const chr_bank_size = 4 * 1024; // 0x1000

    // Offset masks: a window of N bytes has offsets 0..N-1, so mask = N - 1.
    // Only valid because sizes are powers of two (one bit set), so N - 1 is all ones
    // below it:
    //   0x4000 = 0100 0000 0000 0000  ->  0x3FFF = 0011 1111 1111 1111 (low 14 bits)
    //   0x1000 = 0001 0000 0000 0000  ->  0x0FFF = 0000 1111 1111 1111 (low 12 bits)
    const prg_offset_mask = prg_bank_size - 1;
    const chr_offset_mask = chr_bank_size - 1;

    comptime {
        std.debug.assert(std.math.isPowerOfTwo(prg_bank_size));
        std.debug.assert(std.math.isPowerOfTwo(chr_bank_size));
    }

    pub fn cpuRead(self: MMC1, cart: *const Cartridge, addr: u16) u8 {
        const num_banks = cart.prg_rom.len / prg_bank_size;

        // Which 16KB window is the address in? Dividing by the window size counts how
        // many whole windows we are past $8000:
        // $8000-$BFFF -> window 0
        // $C000-$FFFF -> window 1
        const window: u8 = @intCast((addr - 0x8000) / prg_bank_size);

        // Which bank is in that window? This is set by the PP bits of Control
        var bank: usize = 0;
        switch (self.control.prg_mode) {
            // 32KB mode: low bit ignored, the even bank goes at $8000 and the next one
            // at $C000
            0, 1 => {
                bank = (self.prg_bank & 0x0E) + window;
            },
            // $8000 fixed to the first bank, $C000 switchable
            2 => {
                if (window == 0) {
                    bank = 0;
                } else {
                    bank = self.prg_bank;
                }
            },
            // $8000 switchable, $C000 fixed to the last bank (like UxROM)
            3 => {
                if (window == 0) {
                    bank = self.prg_bank;
                } else {
                    bank = num_banks - 1;
                }
            },
        }

        // Offset inside the 16KB window (low 14 bits). Same as addr - window_start for
        // either window
        const offset: usize = addr & prg_offset_mask;

        // % wraps bank numbers the cart doesn't have
        return cart.prg_rom[(bank % num_banks) * prg_bank_size + offset];
    }

    pub fn cpuWrite(self: *MMC1, _: *const Cartridge, addr: u16, val: u8) void {
        // writing a value with bit 7 set ($80 through $FF) to any address in $8000-$FFFF
        // clears the shift register to its initial state
        if (val & 0x80 != 0) {
            self.shift = 0; // reset shift register
            self.count = 0;
            // write Control with (Control OR $0C): $0C sets both PP bits, ie mode 3
            self.control.prg_mode = 3;
            return;
        }
        self.shift |= (val & 1) << self.count;

        // on the fifth write, MMC1 copies bit 0 and the shift register contents into an
        // internal register selected by bits 14 and 13 of the address, and then it clears
        // the shift register.
        self.count += 1;

        if (self.count < 5) return; // not fifth write yet

        // the address picks the register
        switch (@as(u2, @truncate(addr >> 13))) {
            0 => self.control = @bitCast(@as(u5, @truncate(self.shift))),
            1 => self.chr_bank_0 = self.shift,
            2 => self.chr_bank_1 = self.shift,
            3 => self.prg_bank = self.shift & 0x0F,
        }
        self.shift = 0;
        self.count = 0;
    }

    pub fn chrRead(self: MMC1, cart: *const Cartridge, addr: u13) u8 {
        return cart.chr_rom[self.chrIndex(cart, addr)];
    }

    pub fn chrWrite(self: *MMC1, cart: *Cartridge, addr: u13, val: u8) void {
        cart.chr_rom[self.chrIndex(cart, addr)] = val;
    }

    fn chrIndex(self: MMC1, cart: *const Cartridge, addr: u13) usize {
        // MMC1 splits the address space into two 4KB windows, and decides which 4KB chunk
        // of chr_rom appears in each one.
        //
        // First, identify which window the address is in.
        // $0000-$0FFF -> window 0
        // $1000-$1FFF -> window 1
        //
        // Dividing by the window size gives 0 or 1. This is the same as addr >> 12: bit 12
        // is the first bit above the 12 offset bits.
        const window: u8 = @intCast(addr / chr_bank_size);

        // Which bank is in that window? This is set by the C bit of Control
        var bank: u8 = 0;
        if (self.control.chr_bank_mode) {
            // 4kb mode: each window has its own register
            switch (window) {
                0 => bank = self.chr_bank_0,
                else => bank = self.chr_bank_1,
            }
        } else {
            // 8kb mode: chr_bank_0 with low bit ignored, window picks which half
            bank = (self.chr_bank_0 & 0x1E) + window;
        }

        // Offset inside the 4KB window (low 12 bits).
        const offset: usize = addr & chr_offset_mask;
        const num_banks = cart.chr_rom.len / chr_bank_size;
        return (bank % num_banks) * chr_bank_size + offset;
    }
};

// https://www.nesdev.org/wiki/UxROM
//
// Mapper 2. Two 16kb PRG windows in CPU address space:
// $8000-$BFFF: switchable bank, selected by bank register
// $C000-$FFFF: fixed to the last 16kb of PRG-ROM ("fixed to the last bank")
//
// Any write to $8000-$FFFF sets the bank register (low nibble), CHR is always 8kb
// CHR-RAM; mirroring is fixed by solder pad config (same as NROM)
pub const UxROM = struct {
    prg_bank: u8 = 0,

    // Each bank is 16KB
    const prg_bank_size = 16 * 1024;

    pub fn cpuRead(self: UxROM, cart: *const Cartridge, addr: u16) u8 {
        const num_banks = cart.prg_rom.len / prg_bank_size;

        // $8000-$BFFF = switchable bank, selected by prg_bank
        // 17KB switchable PRG rom bank
        if (addr < 0xC000) {
            const bank: usize = self.prg_bank;
            return cart.prg_rom[bank * prg_bank_size + (addr - 0x8000)];
        }

        // $C000-$FFFF 16KB PRG ROM bank, fixed to the last bank
        const bank = num_banks - 1;
        return cart.prg_rom[bank * prg_bank_size + (addr - 0xC000)];
    }

    pub fn cpuWrite(self: *UxROM, cart: *const Cartridge, _: u16, val: u8) void {
        const num_banks = cart.prg_rom.len / prg_bank_size;
        self.prg_bank = @intCast(val % num_banks);
    }

    pub fn chrRead(_: UxROM, cart: *const Cartridge, addr: u13) u8 {
        return cart.chr_rom[addr];
    }

    pub fn chrWrite(_: *UxROM, cart: *Cartridge, addr: u13, val: u8) void {
        cart.chr_rom[addr] = val; // CHR-RAM is writable
    }
};

// NROM https://www.nesdev.org/wiki/NROM
pub const NROM = struct {
    // NROM has no state, no banks to switch. All banks are fixed. The cart's flat prg_rom
    // and chr_rom slices are the memory map.
    //
    pub fn cpuRead(_: NROM, cart: *const Cartridge, addr: u16) u8 {
        // For NROM: if PRG is 16KB (1 bank), mirror it to both 0x8000 and 0xC000
        // if PRG is 32KB (2 banks), map them sequentially
        const prg_addr = (addr - 0x8000) % cart.prg_rom.len;
        return cart.prg_rom[prg_addr];
    }

    pub fn cpuWrite(_: NROM, _: *const Cartridge, _: u16, _: u8) void {
        // Writes to $8000-$FFFF on NROM do nothing. ROM is read-only
    }

    pub fn chrRead(_: NROM, cart: *const Cartridge, addr: u13) u8 {
        return cart.chr_rom[addr];
    }

    pub fn chrWrite(_: *NROM, _: *Cartridge, _: u13, _: u8) void {
        // NROM uses CHR-ROM (read-only). Writes are no-op
    }
};

// CNROM https://www.nesdev.org/wiki/CNROM
pub const CNROM = struct {
    // CNROM is a discrete-logic circuit board providing up to four 8KB banks of CHR-ROM.
    //
    // chr_bank controls which 8KB bank the PPU sees. This is the 4-bit-latch mentioned in
    // docs.
    chr_bank: u8 = 0,

    // Each bank is 8KB in size.
    const chr_bank_size = 8 * 1024;

    pub fn cpuRead(_: CNROM, cart: *const Cartridge, addr: u16) u8 {
        // CPU 8000-FFFF: 32 KiB unbanked PRG-ROM.
        // addr - 0x8000 to turn CPU address into the position inside the chip.
        // % mirrors 16KB boards into both halves of the window.
        return cart.prg_rom[(addr - 0x8000) % cart.prg_rom.len];
    }

    pub fn cpuWrite(self: *CNROM, cart: *const Cartridge, _: u16, val: u8) void {
        // Regular mapper bank select. States "responds to writes to CPU $8000-$FFFF
        // This tells us that bus will call cart.cpuWrite, which will end up in
        // {mapper}.cpuWrite.
        //
        // Now we break down the diagram
        //
        // A~[1... .... .... ....] → ignore the address
        //
        // A~ is the address but, and D~ is the data bus. Here, A~ will show 1 or 0, and .
        // means to ignore. In this slice, bit 15 has to be 1, and bit 15 = 1 is exactly
        // $8000-$FFFF
        //
        // Then, D~[..DC ..BA] -> bits 0-1 of the byte are the bank
        // bit: 7  6  5  4  3  2  1  0
        //      .  .  D  C  .  .  B  A
        //
        // B and A are labelled CHR A14..A13 (8 KiB bank) in diagram
        // C and D labelled security diodes.
        // dots unused just like in A~
        //
        // B and A are what dictate which bank is read. Bank number is B A read together,
        // which is 11 in binary, which is then 3.
        //
        // diagram:   .  .  D  C   .  .  B  A
        // mask:      0  0  0  0   0  0  1  1   =  0000 0011  =  0x03
        //
        // The bank number has to fit. Game may write $02 or $03, but the cartridge may
        // only have banks 0 and 1. On the real board, the extra bits aren't wired to
        // anything so they have no effect. % num_banks does the same thing, wrapping the
        // number into 0 or 1
        const num_banks = cart.chr_rom.len / chr_bank_size;
        self.chr_bank = @intCast(val % num_banks);
    }

    pub fn chrRead(self: CNROM, cart: *const Cartridge, addr: u13) u8 {
        // chr_bank is set by cpuWrite. Picks which 8kb slice of chr_rom the PPU sees.
        const bank: usize = self.chr_bank;
        // Window begins at 0, so addr is already the offset inside the bank, no need to
        // offset again.
        return cart.chr_rom[bank * chr_bank_size + addr];
    }

    pub fn chrWrite(_: *CNROM, _: *Cartridge, _: u13, _: u8) void {
        // CNROM uses CHR-ROM (read-only). Writes are no-op
    }
};

// The NES was deliberately cheap (1983 hardware, designed to lose to home computers on
// price). So, Nintendo offloaded the "make this game bigger" problem onto the cartridge:
// if you want more ROM, put login on your cart that fakes a larger memory space by
// swapping chunks in and out.
//
// That logic is the mapper!
//
// NROM is the "no mapper" mapper: no extra chip, just two ROM chips wired directly to the
// bus.
pub const Mapper = union(enum) {
    nrom: NROM,
    uxrom: UxROM,
    cnrom: CNROM,
    mmc1: MMC1,

    pub fn init(mapper_number: u8) !Mapper {
        return switch (mapper_number) {
            0 => .{ .nrom = .{} },
            1 => .{ .mmc1 = .{} },
            2 => .{ .uxrom = .{} },
            3 => .{ .cnrom = .{} },
            else => error.UnsupportedMapper,
        };
    }
};

// Builds a Cartridge from memory
fn testCart(prg_rom: []const u8, chr_rom: []u8, mapper: Mapper) Cartridge {
    return .{
        .header = .{ .prg_rom_size = 0, .chr_rom_size = 0 },
        .prg_rom = prg_rom,
        .chr_rom = chr_rom,
        .mapper = mapper,
    };
}

// Writes bank number n into every byte of buf
fn fillBanks(buf: []u8, bank_size: usize) void {
    for (buf, 0..) |*b, i| b.* = @intCast(i / bank_size);
}

// CNROM has one register, this plays a role in bank selection. When the CPU writes to
// $8000-$FFFF, the value is the number of the bank
test "CNROM write to $8000-$FFFF" {
    var prg: [32 * 1024]u8 = @splat(0);
    var chr: [32 * 1024]u8 = undefined;
    fillBanks(&chr, 8 * 1024);

    var cart = testCart(&prg, &chr, .{ .cnrom = .{} });

    // Game selects bank 2, e.g. before drawing its title screen. Any write between
    // $8000-$FFFF is fine here for testing purposes.
    cart.cpuWrite(0x8000, 2);

    // First and last bytes of PPU window should both come from bank 2
    try T.expectEqual(2, cart.chrRead(0x0000));
    try T.expectEqual(2, cart.chrRead(0x1FFF));
}
