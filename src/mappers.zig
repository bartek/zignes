const std = @import("std");
const Cartridge = @import("cartridge.zig").Cartridge;
const T = std.testing;

pub const Mirroring = enum { horizontal, vertical };

// Mapper notes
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
// ---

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

    pub fn init(mapper_number: u8) !Mapper {
        return switch (mapper_number) {
            0 => .{ .nrom = .{} },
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
    var prg = [_]u8{0} ** (32 * 1024);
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
