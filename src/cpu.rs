use std::collections::HashMap;

use lazy_static::lazy_static;
use std::hint::unreachable_unchecked;

fn fill_opcodes() -> HashMap<u8, (Op, AddrMode, u8)> {
    let mut opcodes: HashMap<u8, (Op, AddrMode, u8)> = HashMap::new();
    opcodes.insert(0x00, (Op::BRK, AddrMode::Impl, 7));
    opcodes.insert(0xA9, (Op::LDA, AddrMode::Imm, 2));
    opcodes.insert(0xAD, (Op::LDA, AddrMode::Abs, 4));
    opcodes.insert(0x8D, (Op::STA, AddrMode::Abs, 4));
    opcodes
}

lazy_static! {
    static ref OPCODES: HashMap<u8, (Op, AddrMode, u8)> = {
        fill_opcodes()
    };
}

struct RAM {
    ram: [u8; RAM::SIZE]
}

impl RAM {
    const SIZE: usize = std::u16::MAX as usize + 1;

    fn read(&self, addr: u16) -> u8 {
        self.ram[addr as usize]
    }

    fn write(&mut self, addr: u16, byte: u8) {
        self.ram[addr as usize] = byte;
    }
}

#[derive(Eq, PartialEq, Copy, Clone, Debug)]
enum Op {
    ADC,
    AND,
    ASL,
    BCC,
    BCS,
    BEQ,
    BIT,
    BMI,
    BNE,
    BPL,
    BRK,
    BVC,
    BVS,
    CLC,
    CLD,
    CLI,
    CLV,
    CMP,
    CPX,
    CPY,
    DEC,
    DEX,
    DEY,
    EOR,
    INC,
    INX,
    INY,
    JMP,
    JSR,
    LDA,
    LDX,
    LDY,
    LSR,
    NOP,
    ORA,
    PHA,
    PHP,
    PLA,
    PLP,
    ROL,
    ROR,
    RTI,
    RTS,
    SBC,
    SEC,
    SED,
    SEI,
    STA,
    STX,
    STY,
    TAX,
    TAY,
    TSX,
    TXA,
    TXS,
    TYA,
}

#[derive(Eq, PartialEq, Copy, Clone, Debug)]
enum AddrMode {
    Impl,
    A,
    Abs,
    AbsX,
    AbsY,
    Imm,
    Ind,
    IndX,
    YInd,
    Rel,
    Zpg,
    ZpgX,
    ZpgY,
}

#[derive(Eq, PartialEq, Copy, Clone, Debug)]
struct Flags {
    n: bool,
    v: bool,
    d: bool,
    i: bool,
    z: bool,
    c: bool,
}

impl std::convert::From<Flags> for u8 {
    fn from(flags: Flags) -> Self {
        let mut bits: u8 = 0b00000000;
        if flags.n { bits |= 0b10000000 }
        if flags.v { bits |= 0b01000000 }
        if flags.d { bits |= 0b00001000 }
        if flags.i { bits |= 0b00000100 }
        if flags.z { bits |= 0b00000010 }
        if flags.c { bits |= 0b00000001 }
        bits
    }
}

struct Mos6502<'a> {
    a: u8,
    x: u8,
    y: u8,
    pc: u16,
    sp: u8,
    flags: Flags,
    cycles_left: u8,
    ram: &'a mut RAM,
}

impl<'a> Mos6502<'a> {
    pub fn new(ram: &'a mut RAM) -> Self {
        Self {
            a: 0x00,
            x: 0x00,
            y: 0x00,
            pc: 0x0000,
            sp: 0x00,
            flags: Flags {
                n: false,
                v: false,
                d: false,
                i: false,
                z: false,
                c: false,
            },
            cycles_left: 0,
            ram,
        }
    }

    pub fn tick(&mut self) {
        if self.cycles_left != 0 {
            self.cycles_left -= 1;
        } else {
            let opcode = self.fetch_next_byte();
            let (op, addr_mode, cycles) = OPCODES[&opcode];
            self.cycles_left += cycles;

            match op {
                Op::ADC => {
                    let operand = self.fetch_operand(addr_mode);
                    self.check_negative(operand);
                    self.check_zero(operand);

                    let (result, carry) = if self.flags.c {
                        operand.overflowing_add(self.a)
                    } else {
                        operand.overflowing_add(self.a + 1)
                    };

                    self.flags.c = carry;
                    self.a = result;
                }
                Op::AND => {
                    let operand = self.fetch_operand(addr_mode);

                    self.check_negative(operand);
                    self.check_zero(operand);

                    self.a = self.a & operand;
                }
                Op::ASL => {
                    let (operand, addr) = self.fetch_operand_and_addr(addr_mode);
                    self.check_negative(operand);
                    self.check_zero(operand);

                    let (result, carry) = operand.overflowing_shl(1);

                    self.flags.c = carry;

                    self.bus_write(addr, result);
                }
                Op::BCC => { unimplemented!("Op::BCC") }
                Op::BCS => { unimplemented!("Op::BCS") }
                Op::BEQ => { unimplemented!("Op::BEQ") }
                Op::BIT => { unimplemented!("Op::BIT") }
                Op::BMI => { unimplemented!("Op::BMI") }
                Op::BNE => { unimplemented!("Op::BNE") }
                Op::BPL => { unimplemented!("Op::BPL") }
                Op::BRK => { unimplemented!("Op::BRK") }
                Op::BVC => { unimplemented!("Op::BVC") }
                Op::BVS => { unimplemented!("Op::BVS") }
                Op::CLC => { self.flags.c = false; }
                Op::CLD => { self.flags.d = false; }
                Op::CLI => { self.flags.i = false; }
                Op::CLV => { self.flags.v = false; }
                Op::CMP => { unimplemented!("Op::CMP") }
                Op::CPX => { unimplemented!("Op::CPX") }
                Op::CPY => { unimplemented!("Op::CPY") }
                Op::DEC => {
                    let (operand, addr) = self.fetch_operand_and_addr(addr_mode);
                    self.check_negative(operand);
                    self.check_zero(operand);

                    self.bus_write(addr, operand - 1);
                }
                Op::DEX => {
                    self.check_negative(self.x);
                    self.check_zero(self.x);
                    self.x -= 1;
                }
                Op::DEY => {
                    self.check_negative(self.y);
                    self.check_zero(self.y);
                    self.y -= 1;
                }
                Op::EOR => {
                    let operand = self.fetch_operand(addr_mode);
                    self.check_negative(operand);
                    self.check_zero(operand);

                    self.a = self.a ^ operand;
                }
                Op::INC => {
                    let (operand, addr) = self.fetch_operand_and_addr(addr_mode);
                    self.check_negative(operand);
                    self.check_zero(operand);

                    self.bus_write(addr, operand + 1);
                }
                Op::INX => {
                    self.check_negative(self.x);
                    self.check_zero(self.x);
                    self.x += 1;
                }
                Op::INY => {
                    self.check_negative(self.y);
                    self.check_zero(self.y);
                    self.y += 1;
                }
                Op::JMP => { unimplemented!("Op::JMP") }
                Op::JSR => { unimplemented!("Op::JSR") }
                Op::LDA => {
                    let operand = self.fetch_operand(addr_mode);

                    self.check_negative(operand);
                    self.check_zero(operand);

                    self.a = operand;
                }
                Op::LDX => {
                    let operand = self.fetch_operand(addr_mode);

                    self.check_negative(operand);
                    self.check_zero(operand);

                    self.x = operand;
                }
                Op::LDY => {
                    let operand = self.fetch_operand(addr_mode);

                    self.check_negative(operand);
                    self.check_zero(operand);

                    self.y = operand;
                }
                Op::LSR => {
                    let (operand, addr) = self.fetch_operand_and_addr(addr_mode);

                    let (result, carry) = operand.overflowing_shr(1);

                    self.flags.n = false;
                    self.flags.c = carry;

                    self.check_zero(operand);

                    self.bus_write(addr, result);
                }
                Op::NOP => {}
                Op::ORA => {
                    let operand = self.fetch_operand(addr_mode);

                    self.check_negative(operand);
                    self.check_zero(operand);

                    self.a = self.a | operand;
                }
                Op::PHA => { self.bus_write(self.sp.into(), self.a) }
                Op::PHP => { self.bus_write(self.sp.into(), self.flags.into()) }
                Op::PLA => { self.a = self.bus_read(self.sp.into()) }
                Op::PLP => { unimplemented!("Op::PLP") }
                Op::ROL => { unimplemented!("Op::ROL") }
                Op::ROR => { unimplemented!("Op::ROR") }
                Op::RTI => { unimplemented!("Op::RTI") }
                Op::RTS => { unimplemented!("Op::RTS") }
                Op::SBC => { unimplemented!("Op::SBC") }
                Op::SEC => { self.flags.c = false }
                Op::SED => { self.flags.d = false }
                Op::SEI => { self.flags.i = false }
                Op::STA => {
                    let addr = self.fetch_addr(addr_mode);
                    self.bus_write(addr, self.a);
                }
                Op::STX => {
                    let addr = self.fetch_addr(addr_mode);
                    self.bus_write(addr, self.x);
                }
                Op::STY => {
                    let addr = self.fetch_addr(addr_mode);
                    self.bus_write(addr, self.y);
                }
                Op::TAX => {
                    self.check_negative(self.a);
                    self.check_zero(self.a);
                    self.x = self.a;
                }
                Op::TAY => {
                    self.check_negative(self.a);
                    self.check_zero(self.a);
                    self.y = self.a;
                }
                Op::TXA => {
                    self.check_negative(self.x);
                    self.check_zero(self.x);
                    self.a = self.x;
                }
                Op::TYA => {
                    self.check_negative(self.y);
                    self.check_zero(self.y);
                    self.a = self.y;
                }
                Op::TSX => { self.x = self.sp; }
                Op::TXS => { self.sp = self.x; }
            }
        }
    }

//    fn log_op(&mut self, op: Op, addr_mode: AddrMode) {
//        {
//            let operand_as_str = match addr_mode {
//                AddrMode::Impl => "".to_owned(),
//                AddrMode::A => " A".to_owned(),
//                AddrMode::Abs => format!(" ${:02X}{:02X}", self.arg2, self.arg1),
//                AddrMode::AbsX => format!(" ${:02X}{:02X},X", self.arg2, self.arg1),
//                AddrMode::AbsY => format!(" ${:02X}{:02X},Y", self.arg2, self.arg1),
//                AddrMode::Imm => format!(" #${:02X}", self.arg1),
//                AddrMode::Ind => format!(" (${:02X}{:02X})", self.arg2, self.arg1),
//                AddrMode::IndX => format!(" (${:02X},X)", self.arg1),
//                AddrMode::YInd => format!(" (${:02X},Y)", self.arg1),
//                AddrMode::Rel => format!(" ${:02X}", self.arg1),
//                AddrMode::Zpg => format!(" ${:02X}", self.arg1),
//                AddrMode::ZpgX => format!(" ${:02X},X", self.arg1),
//                AddrMode::ZpgY => format!(" ${:02X},Y", self.arg1),
//            };
//
//            println!("{:?}{}", op, operand_as_str);
//            println!("Eff addr: ${:04X}", self.eff_addr);
//        }
//    }

    fn fetch_addr(&mut self, addr_mode: AddrMode) -> u16 {
        match addr_mode {
            AddrMode::Impl | AddrMode::A | AddrMode::Imm => { unreachable!() }
            AddrMode::Abs => {
                let low = self.fetch_next_byte();
                let hi = self.fetch_next_byte();
                u16::from_le_bytes([low, hi])
            }
            AddrMode::AbsX => {
                let low = self.fetch_next_byte();
                let mut hi = self.fetch_next_byte();

                let (addr, page_crossed) = low.overflowing_add(self.x);

                let page = if page_crossed {
                    self.cycles_left += 1;
                    hi + 1
                } else {
                    hi
                };

                u16::from_le_bytes([addr, page])
            }
            AddrMode::AbsY => {
                let low = self.fetch_next_byte();
                let hi = self.fetch_next_byte();

                let (addr, page_crossed) = low.overflowing_add(self.y);

                let page = if page_crossed {
                    self.cycles_left += 1;
                    hi + 1
                } else {
                    hi
                };

                u16::from_le_bytes([addr, page])
            }
            AddrMode::Ind => {
                let low = self.fetch_next_byte();
                let hi = self.fetch_next_byte();
                let read_addr = u16::from_le_bytes([low, hi]);

                let low2 = self.bus_read(read_addr);
                let hi2 = self.bus_read(read_addr + 0x01);
                u16::from_le_bytes([low2, hi2])
            }
            AddrMode::IndX => {
                let low = self.fetch_next_byte();

                let (addr, _) = low.overflowing_add(self.x);
                let read_addr = u16::from_le_bytes([addr, 0x00]);

                let low2 = self.bus_read(read_addr);
                let hi2 = self.bus_read(read_addr + 0x01);
                u16::from_le_bytes([low2, hi2])
            }
            AddrMode::YInd => {
                let low = self.fetch_next_byte();

                let read_addr = u16::from_le_bytes([low, 0x00]);

                let low2 = self.bus_read(read_addr);
                let hi2 = self.bus_read(read_addr + 0x01);

                let (addr, page_crossed) = low2.overflowing_add(self.y);

                let page = if page_crossed {
                    self.cycles_left += 1;
                    hi2 + 1
                } else {
                    hi2
                };

                u16::from_le_bytes([addr, page])
            }
            AddrMode::Rel => {
                unimplemented!();
                let low = self.fetch_next_byte();
                let bytes = self.pc.to_le_bytes();

                let (addr, page_crossed) = bytes[0].overflowing_add(low);

                let page = if page_crossed {
                    self.cycles_left += 1;
                    bytes[1] + 1
                } else {
                    bytes[1]
                };

                // add 1 or 2 cycles
                u16::from_le_bytes([addr, page])
            }
            AddrMode::Zpg => {
                let low = self.fetch_next_byte();
                u16::from_le_bytes([low, 0x00])
            }
            AddrMode::ZpgX => {
                let low = self.fetch_next_byte();
                let (addr, _) = low.overflowing_add(self.x);
                u16::from_le_bytes([addr, 0x00])
            }
            AddrMode::ZpgY => {
                let low = self.fetch_next_byte();
                let (addr, _) = low.overflowing_add(self.y);
                u16::from_le_bytes([addr, 0x00])
            }
        }
    }

    fn fetch_operand(&mut self, addr_mode: AddrMode) -> u8 {
        match addr_mode {
            AddrMode::Impl | AddrMode::Rel => { unreachable!() }
            AddrMode::A => { self.a }
            AddrMode::Imm => { self.fetch_next_byte() }
            _ => {
                let addr = self.fetch_addr(addr_mode);
                self.bus_read(addr)
            }
        }
    }

    fn fetch_operand_and_addr(&mut self, addr_mode: AddrMode) -> (u8, u16) {
        match addr_mode {
            AddrMode::Impl | AddrMode::A | AddrMode::Imm | AddrMode::Rel => { unreachable!() }
            _ => {
                let addr = self.fetch_addr(addr_mode);
                (self.bus_read(addr), addr)
            }
        }
    }

    fn fetch_next_byte(&mut self) -> u8 {
        let byte = self.bus_read(self.pc);
        self.pc += 1;
        byte
    }

    fn bus_read(&mut self, addr: u16) -> u8 {
        self.ram.read(addr)
    }

    fn bus_write(&mut self, addr: u16, byte: u8) {
        self.ram.write(addr, byte);
    }

    fn check_negative(&mut self, opl: u8) {
        self.flags.n = opl & 0b10000000 == 0b10000000
    }

    fn check_zero(&mut self, opl: u8) {
        self.flags.z = opl == 0x00
    }
}

#[cfg(test)]
mod test {
    use std::io::Write;

    use super::*;

    #[test]
    fn simple_load_store() {
        let mut ram = RAM { ram: [0x00; RAM::SIZE] };

        (&mut ram.ram[0x0000..]).write(&[
            /* LDA #$01  */ 0xA9, 0x01,
            /* STA $0200 */ 0x8D, 0x00, 0x02,
            /* LDA $CAFE */ 0xAD, 0xFE, 0xCA,
            /* STA $0201 */ 0x8D, 0x01, 0x02,
            /* LDA #$08  */ 0xA9, 0x08,
            /* STA $0202 */ 0x8D, 0x02, 0x02,
        ]);

        (&mut ram.ram[0xCAFE..]).write(&[
            0xEF,
        ]);

        let mut cpu = Mos6502::new(&mut ram);
        for _ in 0..20 {
            cpu.tick();
        };

        assert_eq!(ram.read(0xCAFE), 0xEF);
        assert_eq!(ram.read(0x0200), 0x01);
        assert_eq!(ram.read(0x0201), 0xEF);
    }
}
