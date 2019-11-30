use std::collections::HashMap;

use lazy_static::lazy_static;
use bitflags::bitflags;

fn fill_opcodes() -> HashMap<u8, (Op, AddrMode, u32)> {
    let mut opcodes: HashMap<u8, (Op, AddrMode, u32)> = HashMap::new();
    opcodes.insert(0x00, (Op::BRK, AddrMode::Impl, 7));
    opcodes.insert(0x01, (Op::ORA, AddrMode::ZpgX, 6));
    opcodes.insert(0x02, (Op::XXX, AddrMode::Impl, 2));
    opcodes.insert(0x03, (Op::XXX, AddrMode::Impl, 8));
    opcodes.insert(0x04, (Op::NOP, AddrMode::Impl, 3));
    opcodes.insert(0x05, (Op::ORA, AddrMode::Zpg, 3));
    opcodes.insert(0x06, (Op::ASL, AddrMode::Zpg, 5));
    opcodes.insert(0x07, (Op::XXX, AddrMode::Impl, 5));
    opcodes.insert(0x08, (Op::PHP, AddrMode::Impl, 3));
    opcodes.insert(0x09, (Op::ORA, AddrMode::Imm, 2));
    opcodes.insert(0x0A, (Op::ASL, AddrMode::Impl, 2));
    opcodes.insert(0x0B, (Op::XXX, AddrMode::Impl, 2));
    opcodes.insert(0x0C, (Op::NOP, AddrMode::Impl, 4));
    opcodes.insert(0x0D, (Op::ORA, AddrMode::Abs, 4));
    opcodes.insert(0x0E, (Op::ASL, AddrMode::Abs, 6));
    opcodes.insert(0x0F, (Op::XXX, AddrMode::Impl, 6));
    opcodes.insert(0x10, (Op::BPL, AddrMode::Rel, 2));
    opcodes.insert(0x11, (Op::ORA, AddrMode::ZpgY, 5));
    opcodes.insert(0x12, (Op::XXX, AddrMode::Impl, 2));
    opcodes.insert(0x13, (Op::XXX, AddrMode::Impl, 8));
    opcodes.insert(0x14, (Op::NOP, AddrMode::Impl, 4));
    opcodes.insert(0x15, (Op::ORA, AddrMode::ZpgX, 4));
    opcodes.insert(0x16, (Op::ASL, AddrMode::ZpgX, 6));
    opcodes.insert(0x17, (Op::XXX, AddrMode::Impl, 6));
    opcodes.insert(0x18, (Op::CLC, AddrMode::Impl, 2));
    opcodes.insert(0x19, (Op::ORA, AddrMode::AbsY, 4));
    opcodes.insert(0x1A, (Op::NOP, AddrMode::Impl, 2));
    opcodes.insert(0x1B, (Op::XXX, AddrMode::Impl, 7));
    opcodes.insert(0x1C, (Op::NOP, AddrMode::Impl, 4));
    opcodes.insert(0x1D, (Op::ORA, AddrMode::AbsX, 4));
    opcodes.insert(0x1E, (Op::ASL, AddrMode::AbsX, 7));
    opcodes.insert(0x1F, (Op::XXX, AddrMode::Impl, 7));
    opcodes.insert(0x20, (Op::JSR, AddrMode::Abs, 6));
    opcodes.insert(0x21, (Op::AND, AddrMode::ZpgX, 6));
    opcodes.insert(0x22, (Op::XXX, AddrMode::Impl, 2));
    opcodes.insert(0x23, (Op::XXX, AddrMode::Impl, 8));
    opcodes.insert(0x24, (Op::BIT, AddrMode::Zpg, 3));
    opcodes.insert(0x25, (Op::AND, AddrMode::Zpg, 3));
    opcodes.insert(0x26, (Op::ROL, AddrMode::Zpg, 5));
    opcodes.insert(0x27, (Op::XXX, AddrMode::Impl, 5));
    opcodes.insert(0x28, (Op::PLP, AddrMode::Impl, 4));
    opcodes.insert(0x29, (Op::AND, AddrMode::Imm, 2));
    opcodes.insert(0x2A, (Op::ROL, AddrMode::Impl, 2));
    opcodes.insert(0x2B, (Op::XXX, AddrMode::Impl, 2));
    opcodes.insert(0x2C, (Op::BIT, AddrMode::Abs, 4));
    opcodes.insert(0x2D, (Op::AND, AddrMode::Abs, 4));
    opcodes.insert(0x2E, (Op::ROL, AddrMode::Abs, 6));
    opcodes.insert(0x2F, (Op::XXX, AddrMode::Impl, 6));
    opcodes.insert(0x30, (Op::BMI, AddrMode::Rel, 2));
    opcodes.insert(0x31, (Op::AND, AddrMode::ZpgY, 5));
    opcodes.insert(0x32, (Op::XXX, AddrMode::Impl, 2));
    opcodes.insert(0x33, (Op::XXX, AddrMode::Impl, 8));
    opcodes.insert(0x34, (Op::NOP, AddrMode::Impl, 4));
    opcodes.insert(0x35, (Op::AND, AddrMode::ZpgX, 4));
    opcodes.insert(0x36, (Op::ROL, AddrMode::ZpgX, 6));
    opcodes.insert(0x37, (Op::XXX, AddrMode::Impl, 6));
    opcodes.insert(0x38, (Op::SEC, AddrMode::Impl, 2));
    opcodes.insert(0x39, (Op::AND, AddrMode::AbsY, 4));
    opcodes.insert(0x3A, (Op::NOP, AddrMode::Impl, 2));
    opcodes.insert(0x3B, (Op::XXX, AddrMode::Impl, 7));
    opcodes.insert(0x3C, (Op::NOP, AddrMode::Impl, 4));
    opcodes.insert(0x3D, (Op::AND, AddrMode::AbsX, 4));
    opcodes.insert(0x3E, (Op::ROL, AddrMode::AbsX, 7));
    opcodes.insert(0x3F, (Op::XXX, AddrMode::Impl, 7));
    opcodes.insert(0x40, (Op::RTI, AddrMode::Impl, 6));
    opcodes.insert(0x41, (Op::EOR, AddrMode::ZpgX, 6));
    opcodes.insert(0x42, (Op::XXX, AddrMode::Impl, 2));
    opcodes.insert(0x43, (Op::XXX, AddrMode::Impl, 8));
    opcodes.insert(0x44, (Op::NOP, AddrMode::Impl, 3));
    opcodes.insert(0x45, (Op::EOR, AddrMode::Zpg, 3));
    opcodes.insert(0x46, (Op::LSR, AddrMode::Zpg, 5));
    opcodes.insert(0x47, (Op::XXX, AddrMode::Impl, 5));
    opcodes.insert(0x48, (Op::PHA, AddrMode::Impl, 3));
    opcodes.insert(0x49, (Op::EOR, AddrMode::Imm, 2));
    opcodes.insert(0x4A, (Op::LSR, AddrMode::Impl, 2));
    opcodes.insert(0x4B, (Op::XXX, AddrMode::Impl, 2));
    opcodes.insert(0x4C, (Op::JMP, AddrMode::Abs, 3));
    opcodes.insert(0x4D, (Op::EOR, AddrMode::Abs, 4));
    opcodes.insert(0x4E, (Op::LSR, AddrMode::Abs, 6));
    opcodes.insert(0x4F, (Op::XXX, AddrMode::Impl, 6));
    opcodes.insert(0x50, (Op::BVC, AddrMode::Rel, 2));
    opcodes.insert(0x51, (Op::EOR, AddrMode::ZpgY, 5));
    opcodes.insert(0x52, (Op::XXX, AddrMode::Impl, 2));
    opcodes.insert(0x53, (Op::XXX, AddrMode::Impl, 8));
    opcodes.insert(0x54, (Op::NOP, AddrMode::Impl, 4));
    opcodes.insert(0x55, (Op::EOR, AddrMode::ZpgX, 4));
    opcodes.insert(0x56, (Op::LSR, AddrMode::ZpgX, 6));
    opcodes.insert(0x57, (Op::XXX, AddrMode::Impl, 6));
    opcodes.insert(0x58, (Op::CLI, AddrMode::Impl, 2));
    opcodes.insert(0x59, (Op::EOR, AddrMode::AbsY, 4));
    opcodes.insert(0x5A, (Op::NOP, AddrMode::Impl, 2));
    opcodes.insert(0x5B, (Op::XXX, AddrMode::Impl, 7));
    opcodes.insert(0x5C, (Op::NOP, AddrMode::Impl, 4));
    opcodes.insert(0x5D, (Op::EOR, AddrMode::AbsX, 4));
    opcodes.insert(0x5E, (Op::LSR, AddrMode::AbsX, 7));
    opcodes.insert(0x5F, (Op::XXX, AddrMode::Impl, 7));
    opcodes.insert(0x60, (Op::RTS, AddrMode::Impl, 6));
    opcodes.insert(0x61, (Op::ADC, AddrMode::ZpgX, 6));
    opcodes.insert(0x62, (Op::XXX, AddrMode::Impl, 2));
    opcodes.insert(0x63, (Op::XXX, AddrMode::Impl, 8));
    opcodes.insert(0x64, (Op::NOP, AddrMode::Impl, 3));
    opcodes.insert(0x65, (Op::ADC, AddrMode::Zpg, 3));
    opcodes.insert(0x66, (Op::ROR, AddrMode::Zpg, 5));
    opcodes.insert(0x67, (Op::XXX, AddrMode::Impl, 5));
    opcodes.insert(0x68, (Op::PLA, AddrMode::Impl, 4));
    opcodes.insert(0x69, (Op::ADC, AddrMode::Imm, 2));
    opcodes.insert(0x6A, (Op::ROR, AddrMode::Impl, 2));
    opcodes.insert(0x6B, (Op::XXX, AddrMode::Impl, 2));
    opcodes.insert(0x6C, (Op::JMP, AddrMode::Ind, 5));
    opcodes.insert(0x6D, (Op::ADC, AddrMode::Abs, 4));
    opcodes.insert(0x6E, (Op::ROR, AddrMode::Abs, 6));
    opcodes.insert(0x6F, (Op::XXX, AddrMode::Impl, 6));
    opcodes.insert(0x70, (Op::BVS, AddrMode::Rel, 2));
    opcodes.insert(0x71, (Op::ADC, AddrMode::ZpgY, 5));
    opcodes.insert(0x72, (Op::XXX, AddrMode::Impl, 2));
    opcodes.insert(0x73, (Op::XXX, AddrMode::Impl, 8));
    opcodes.insert(0x74, (Op::NOP, AddrMode::Impl, 4));
    opcodes.insert(0x75, (Op::ADC, AddrMode::ZpgX, 4));
    opcodes.insert(0x76, (Op::ROR, AddrMode::ZpgX, 6));
    opcodes.insert(0x77, (Op::XXX, AddrMode::Impl, 6));
    opcodes.insert(0x78, (Op::SEI, AddrMode::Impl, 2));
    opcodes.insert(0x79, (Op::ADC, AddrMode::AbsY, 4));
    opcodes.insert(0x7A, (Op::NOP, AddrMode::Impl, 2));
    opcodes.insert(0x7B, (Op::XXX, AddrMode::Impl, 7));
    opcodes.insert(0x7C, (Op::NOP, AddrMode::Impl, 4));
    opcodes.insert(0x7D, (Op::ADC, AddrMode::AbsX, 4));
    opcodes.insert(0x7E, (Op::ROR, AddrMode::AbsX, 7));
    opcodes.insert(0x7F, (Op::XXX, AddrMode::Impl, 7));
    opcodes.insert(0x80, (Op::NOP, AddrMode::Impl, 2));
    opcodes.insert(0x81, (Op::STA, AddrMode::ZpgX, 6));
    opcodes.insert(0x82, (Op::NOP, AddrMode::Impl, 2));
    opcodes.insert(0x83, (Op::XXX, AddrMode::Impl, 6));
    opcodes.insert(0x84, (Op::STY, AddrMode::Zpg, 3));
    opcodes.insert(0x85, (Op::STA, AddrMode::Zpg, 3));
    opcodes.insert(0x86, (Op::STX, AddrMode::Zpg, 3));
    opcodes.insert(0x87, (Op::XXX, AddrMode::Impl, 3));
    opcodes.insert(0x88, (Op::DEY, AddrMode::Impl, 2));
    opcodes.insert(0x89, (Op::NOP, AddrMode::Impl, 2));
    opcodes.insert(0x8A, (Op::TXA, AddrMode::Impl, 2));
    opcodes.insert(0x8B, (Op::XXX, AddrMode::Impl, 2));
    opcodes.insert(0x8C, (Op::STY, AddrMode::Abs, 4));
    opcodes.insert(0x8D, (Op::STA, AddrMode::Abs, 4));
    opcodes.insert(0x8E, (Op::STX, AddrMode::Abs, 4));
    opcodes.insert(0x8F, (Op::XXX, AddrMode::Impl, 4));
    opcodes.insert(0x90, (Op::BCC, AddrMode::Rel, 2));
    opcodes.insert(0x91, (Op::STA, AddrMode::ZpgY, 6));
    opcodes.insert(0x92, (Op::XXX, AddrMode::Impl, 2));
    opcodes.insert(0x93, (Op::XXX, AddrMode::Impl, 6));
    opcodes.insert(0x94, (Op::STY, AddrMode::ZpgX, 4));
    opcodes.insert(0x95, (Op::STA, AddrMode::ZpgX, 4));
    opcodes.insert(0x96, (Op::STX, AddrMode::ZpgY, 4));
    opcodes.insert(0x97, (Op::XXX, AddrMode::Impl, 4));
    opcodes.insert(0x98, (Op::TYA, AddrMode::Impl, 2));
    opcodes.insert(0x99, (Op::STA, AddrMode::AbsY, 5));
    opcodes.insert(0x9A, (Op::TXS, AddrMode::Impl, 2));
    opcodes.insert(0x9B, (Op::XXX, AddrMode::Impl, 5));
    opcodes.insert(0x9C, (Op::NOP, AddrMode::Impl, 5));
    opcodes.insert(0x9D, (Op::STA, AddrMode::AbsX, 5));
    opcodes.insert(0x9E, (Op::XXX, AddrMode::Impl, 5));
    opcodes.insert(0x9F, (Op::XXX, AddrMode::Impl, 5));
    opcodes.insert(0xA0, (Op::LDY, AddrMode::Imm, 2));
    opcodes.insert(0xA1, (Op::LDA, AddrMode::ZpgX, 6));
    opcodes.insert(0xA2, (Op::LDX, AddrMode::Imm, 2));
    opcodes.insert(0xA3, (Op::XXX, AddrMode::Impl, 6));
    opcodes.insert(0xA4, (Op::LDY, AddrMode::Zpg, 3));
    opcodes.insert(0xA5, (Op::LDA, AddrMode::Zpg, 3));
    opcodes.insert(0xA6, (Op::LDX, AddrMode::Zpg, 3));
    opcodes.insert(0xA7, (Op::XXX, AddrMode::Impl, 3));
    opcodes.insert(0xA8, (Op::TAY, AddrMode::Impl, 2));
    opcodes.insert(0xA9, (Op::LDA, AddrMode::Imm, 2));
    opcodes.insert(0xAA, (Op::TAX, AddrMode::Impl, 2));
    opcodes.insert(0xAB, (Op::XXX, AddrMode::Impl, 2));
    opcodes.insert(0xAC, (Op::LDY, AddrMode::Abs, 4));
    opcodes.insert(0xAD, (Op::LDA, AddrMode::Abs, 4));
    opcodes.insert(0xAE, (Op::LDX, AddrMode::Abs, 4));
    opcodes.insert(0xAF, (Op::XXX, AddrMode::Impl, 4));
    opcodes.insert(0xB0, (Op::BCS, AddrMode::Rel, 2));
    opcodes.insert(0xB1, (Op::LDA, AddrMode::ZpgY, 5));
    opcodes.insert(0xB2, (Op::XXX, AddrMode::Impl, 2));
    opcodes.insert(0xB3, (Op::XXX, AddrMode::Impl, 5));
    opcodes.insert(0xB4, (Op::LDY, AddrMode::ZpgX, 4));
    opcodes.insert(0xB5, (Op::LDA, AddrMode::ZpgX, 4));
    opcodes.insert(0xB6, (Op::LDX, AddrMode::ZpgY, 4));
    opcodes.insert(0xB7, (Op::XXX, AddrMode::Impl, 4));
    opcodes.insert(0xB8, (Op::CLV, AddrMode::Impl, 2));
    opcodes.insert(0xB9, (Op::LDA, AddrMode::AbsY, 4));
    opcodes.insert(0xBA, (Op::TSX, AddrMode::Impl, 2));
    opcodes.insert(0xBB, (Op::XXX, AddrMode::Impl, 4));
    opcodes.insert(0xBC, (Op::LDY, AddrMode::AbsX, 4));
    opcodes.insert(0xBD, (Op::LDA, AddrMode::AbsX, 4));
    opcodes.insert(0xBE, (Op::LDX, AddrMode::AbsY, 4));
    opcodes.insert(0xBF, (Op::XXX, AddrMode::Impl, 4));
    opcodes.insert(0xC0, (Op::CPY, AddrMode::Imm, 2));
    opcodes.insert(0xC1, (Op::CMP, AddrMode::ZpgX, 6));
    opcodes.insert(0xC2, (Op::NOP, AddrMode::Impl, 2));
    opcodes.insert(0xC3, (Op::XXX, AddrMode::Impl, 8));
    opcodes.insert(0xC4, (Op::CPY, AddrMode::Zpg, 3));
    opcodes.insert(0xC5, (Op::CMP, AddrMode::Zpg, 3));
    opcodes.insert(0xC6, (Op::DEC, AddrMode::Zpg, 5));
    opcodes.insert(0xC7, (Op::XXX, AddrMode::Impl, 5));
    opcodes.insert(0xC8, (Op::INY, AddrMode::Impl, 2));
    opcodes.insert(0xC9, (Op::CMP, AddrMode::Imm, 2));
    opcodes.insert(0xCA, (Op::DEX, AddrMode::Impl, 2));
    opcodes.insert(0xCB, (Op::XXX, AddrMode::Impl, 2));
    opcodes.insert(0xCC, (Op::CPY, AddrMode::Abs, 4));
    opcodes.insert(0xCD, (Op::CMP, AddrMode::Abs, 4));
    opcodes.insert(0xCE, (Op::DEC, AddrMode::Abs, 6));
    opcodes.insert(0xCF, (Op::XXX, AddrMode::Impl, 6));
    opcodes.insert(0xD0, (Op::BNE, AddrMode::Rel, 2));
    opcodes.insert(0xD1, (Op::CMP, AddrMode::ZpgY, 5));
    opcodes.insert(0xD2, (Op::XXX, AddrMode::Impl, 2));
    opcodes.insert(0xD3, (Op::XXX, AddrMode::Impl, 8));
    opcodes.insert(0xD4, (Op::NOP, AddrMode::Impl, 4));
    opcodes.insert(0xD5, (Op::CMP, AddrMode::ZpgX, 4));
    opcodes.insert(0xD6, (Op::DEC, AddrMode::ZpgX, 6));
    opcodes.insert(0xD7, (Op::XXX, AddrMode::Impl, 6));
    opcodes.insert(0xD8, (Op::CLD, AddrMode::Impl, 2));
    opcodes.insert(0xD9, (Op::CMP, AddrMode::AbsY, 4));
    opcodes.insert(0xDA, (Op::NOP, AddrMode::Impl, 2));
    opcodes.insert(0xDB, (Op::XXX, AddrMode::Impl, 7));
    opcodes.insert(0xDC, (Op::NOP, AddrMode::Impl, 4));
    opcodes.insert(0xDD, (Op::CMP, AddrMode::AbsX, 4));
    opcodes.insert(0xDE, (Op::DEC, AddrMode::AbsX, 7));
    opcodes.insert(0xDF, (Op::XXX, AddrMode::Impl, 7));
    opcodes.insert(0xE0, (Op::CPX, AddrMode::Imm, 2));
    opcodes.insert(0xE1, (Op::SBC, AddrMode::ZpgX, 6));
    opcodes.insert(0xE2, (Op::NOP, AddrMode::Impl, 2));
    opcodes.insert(0xE3, (Op::XXX, AddrMode::Impl, 8));
    opcodes.insert(0xE4, (Op::CPX, AddrMode::Zpg, 3));
    opcodes.insert(0xE5, (Op::SBC, AddrMode::Zpg, 3));
    opcodes.insert(0xE6, (Op::INC, AddrMode::Zpg, 5));
    opcodes.insert(0xE7, (Op::XXX, AddrMode::Impl, 5));
    opcodes.insert(0xE8, (Op::INX, AddrMode::Impl, 2));
    opcodes.insert(0xE9, (Op::SBC, AddrMode::Imm, 2));
    opcodes.insert(0xEA, (Op::NOP, AddrMode::Impl, 2));
    opcodes.insert(0xEB, (Op::SBC, AddrMode::Impl, 2));
    opcodes.insert(0xEC, (Op::CPX, AddrMode::Abs, 4));
    opcodes.insert(0xED, (Op::SBC, AddrMode::Abs, 4));
    opcodes.insert(0xEE, (Op::INC, AddrMode::Abs, 6));
    opcodes.insert(0xEF, (Op::XXX, AddrMode::Impl, 6));
    opcodes.insert(0xF0, (Op::BEQ, AddrMode::Rel, 2));
    opcodes.insert(0xF1, (Op::SBC, AddrMode::ZpgY, 5));
    opcodes.insert(0xF2, (Op::XXX, AddrMode::Impl, 2));
    opcodes.insert(0xF3, (Op::XXX, AddrMode::Impl, 8));
    opcodes.insert(0xF4, (Op::NOP, AddrMode::Impl, 4));
    opcodes.insert(0xF5, (Op::SBC, AddrMode::ZpgX, 4));
    opcodes.insert(0xF6, (Op::INC, AddrMode::ZpgX, 6));
    opcodes.insert(0xF7, (Op::XXX, AddrMode::Impl, 6));
    opcodes.insert(0xF8, (Op::SED, AddrMode::Impl, 2));
    opcodes.insert(0xF9, (Op::SBC, AddrMode::AbsY, 4));
    opcodes.insert(0xFA, (Op::NOP, AddrMode::Impl, 2));
    opcodes.insert(0xFB, (Op::XXX, AddrMode::Impl, 7));
    opcodes.insert(0xFC, (Op::NOP, AddrMode::Impl, 4));
    opcodes.insert(0xFD, (Op::SBC, AddrMode::AbsX, 4));
    opcodes.insert(0xFE, (Op::INC, AddrMode::AbsX, 7));
    opcodes.insert(0xFF, (Op::XXX, AddrMode::Impl, 7));
    opcodes
}

lazy_static! {
    static ref OPCODES: HashMap<u8, (Op, AddrMode, u32)> = {
        fill_opcodes()
    };
}

trait Addressable {
    fn read(&self, addr: u16) -> u8;
    fn write(&mut self, addr: u16, byte: u8);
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
    XXX,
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

fn disassemble(addr: u16, bus: &dyn Addressable) -> (String, u32) {
    let next_bytes = [bus.read(addr.wrapping_add(0)),
        bus.read(addr.wrapping_add(1)),
        bus.read(addr.wrapping_add(2))];

    let (op, addr_mode, _) = OPCODES[&next_bytes[0]];

    let op_length = match addr_mode {
        AddrMode::Impl | AddrMode::A => 0,
        AddrMode::Abs | AddrMode::AbsX | AddrMode::AbsY => 2,
        AddrMode::Imm => 1,
        AddrMode::Ind => 2,
        AddrMode::IndX => 1,
        AddrMode::YInd => 1,
        AddrMode::Rel => 1,
        AddrMode::Zpg | AddrMode::ZpgX | AddrMode::ZpgY => 1,
    };

    let op_as_str = match addr_mode {
        AddrMode::Impl => "".to_owned(),
        AddrMode::A => " A".to_owned(),
        AddrMode::Abs => format!(" ${:02X}{:02X}", next_bytes[2], next_bytes[1]),
        AddrMode::AbsX => format!(" ${:02X}{:02X},X", next_bytes[2], next_bytes[1]),
        AddrMode::AbsY => format!(" ${:02X}{:02X},Y", next_bytes[2], next_bytes[1]),
        AddrMode::Imm => format!(" #${:02X}", next_bytes[1]),
        AddrMode::Ind => format!(" (${:02X}{:02X})", next_bytes[2], next_bytes[1]),
        AddrMode::IndX => format!(" (${:02X},X)", next_bytes[1]),
        AddrMode::YInd => format!(" (${:02X},Y)", next_bytes[1]),
        AddrMode::Rel => format!(" ${:02X}", next_bytes[1]),
        AddrMode::Zpg => format!(" ${:02X}", next_bytes[1]),
        AddrMode::ZpgX => format!(" ${:02X},X", next_bytes[1]),
        AddrMode::ZpgY => format!(" ${:02X},Y", next_bytes[1]),
    };

    (format!("${:04x}: {:?}{}", addr, op, op_as_str), op_length)
}


bitflags! {
    struct Flags: u8 {
        const N = 0b10000000;
        const V = 0b01000000;
        const B = 0b00100000;
        const D = 0b00001000;
        const I = 0b00000100;
        const Z = 0b00000010;
        const C = 0b00000001;
    }
}

struct Mos6502<'a> {
    a: u8,
    x: u8,
    y: u8,
    pc: u16,
    sp: u8,
    irq: bool,
    nmi: bool,
    flags: Flags,
    cycles_left: u32,
    is_halted: bool,
    bus: &'a mut dyn Addressable,
}

impl<'a> Mos6502<'a> {
    pub fn new(ram: &'a mut dyn Addressable) -> Self {
        Self {
            a: 0x00,
            x: 0x00,
            y: 0x00,
            pc: 0x0000,
            sp: 0x00,
            irq: false,
            nmi: false,
            flags: Flags::empty(),
            cycles_left: 0,
            is_halted: false,
            bus: ram,
        }
    }

    pub fn tick(&mut self) {
        if self.cycles_left != 0 {
            self.cycles_left -= 1;
        } else {
            if self.nmi {
                self.handle_interrupt(0xFFFA);
            } else if self.irq && !self.flags.contains(Flags::I) {
                self.handle_interrupt(0xFFFE);
            } else {
                println!("{}", disassemble(self.pc, self.bus).0);

                let (op, addr_mode, op_cycles) = OPCODES[&self.fetch_next_byte()];
                self.cycles_left += op_cycles;

                self.execute(op, addr_mode);
            }
        }
    }

    fn execute(&mut self, operation: Op, addr_mode: AddrMode) {
        let (operand, dest_addr) = self.fetch_operand(addr_mode);

        match operation {
            Op::ADC => {
                self.check_negative(operand);
                self.check_zero(operand);

                let (result, carry) = operand.overflowing_add(self.a + (self.flags.bits & Flags::C.bits) as u8);

                self.flags.set(Flags::C, carry);
                self.a = result;
            }
            Op::AND => {
                self.check_negative(operand);
                self.check_zero(operand);

                self.a = self.a & operand;
            }
            Op::ASL => {
                self.check_negative(operand);
                self.check_zero(operand);

                let (result, carry) = operand.overflowing_shl(1);

                self.flags.set(Flags::C, carry);

                self.bus.write(dest_addr, result);
            }
            Op::BCC => {
                if !self.flags.contains(Flags::C) {
                    self.jump(dest_addr);
                }
            }
            Op::BCS => {
                if self.flags.contains(Flags::C) {
                    self.jump(dest_addr);
                }
            }
            Op::BEQ => {
                if self.flags.contains(Flags::Z) {
                    self.jump(dest_addr);
                }
            }
            Op::BIT => {
                let temp = self.a & operand;

                self.flags.set(Flags::Z, temp & 0x00FF == 0x00);
                self.flags.set(Flags::N, operand & (1 << 7) != 0x00);
                self.flags.set(Flags::N, operand & (1 << 6) != 0x00);
            }
            Op::BMI => {
                if self.flags.contains(Flags::N) {
                    self.jump(dest_addr);
                }
            }
            Op::BNE => {
                if !self.flags.contains(Flags::Z) {
                    self.jump(dest_addr);
                }
            }
            Op::BPL => {
                if !self.flags.contains(Flags::N) {
                    self.jump(dest_addr);
                }
            }
            Op::BRK => {
                self.pc += 1;

                self.flags.set(Flags::I, true);
                self.push(self.pc.to_le_bytes()[1]);
                self.push(self.pc.to_le_bytes()[0]);

                self.flags.set(Flags::B, true);
                self.push(self.flags.bits);
                self.flags.set(Flags::B, false);

                self.pc = u16::from_le_bytes([self.bus.read(0xFFFE), self.bus.read(0xFFFF)]);
            }
            Op::BVC => {
                if !self.flags.contains(Flags::V) {
                    self.jump(dest_addr);
                }
            }
            Op::BVS => {
                if self.flags.contains(Flags::V) {
                    self.jump(dest_addr);
                }
            }
            Op::CLC => { self.flags.set(Flags::C, false); }
            Op::CLD => { self.flags.set(Flags::D, false); }
            Op::CLI => { self.flags.set(Flags::I, false); }
            Op::CLV => { self.flags.set(Flags::N, false); }
            Op::CMP => {
                let temp = self.a - operand;

                self.flags.set(Flags::C, self.x >= operand);
                self.flags.set(Flags::Z, temp == 0x00);
                self.flags.set(Flags::N, temp & 0x0080 != 0x0000);

                self.cycles_left += 1;
            }
            Op::CPX => {
                let temp = self.a - operand;

                self.flags.set(Flags::C, self.x >= operand);
                self.flags.set(Flags::Z, temp == 0x00);
                self.flags.set(Flags::N, temp & 0x0080 != 0x00);

                self.cycles_left += 1;
            }
            Op::CPY => {
                let temp = self.y - operand;

                self.flags.set(Flags::C, self.y >= operand);
                self.flags.set(Flags::Z, temp == 0x00);
                self.flags.set(Flags::N, temp & 0x0080 != 0x00);

                self.cycles_left += 1;
            }
            Op::DEC => {
                self.check_negative(operand);
                self.check_zero(operand);

                self.bus.write(dest_addr, operand - 1);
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
                self.check_negative(operand);
                self.check_zero(operand);

                self.a = self.a ^ operand;
            }
            Op::INC => {
                self.check_negative(operand);
                self.check_zero(operand);

                self.bus.write(dest_addr, operand + 1);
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
            Op::JMP => {
                self.jump(dest_addr);
            }
            Op::JSR => {
                self.pc -= 1;
                self.push(self.pc.to_le_bytes()[1]);
                self.push(self.pc.to_le_bytes()[0]);
                self.pc = dest_addr;
            }
            Op::LDA => {
                self.check_negative(operand);
                self.check_zero(operand);

                self.a = operand;
            }
            Op::LDX => {
                self.check_negative(operand);
                self.check_zero(operand);

                self.x = operand;
            }
            Op::LDY => {
                self.check_negative(operand);
                self.check_zero(operand);

                self.y = operand;
            }
            Op::LSR => {
                let (result, carry) = operand.overflowing_shr(1);

                self.flags.set(Flags::N, false);
                self.flags.set(Flags::C, carry);

                self.check_zero(operand);

                self.bus.write(dest_addr, result);
            }
            Op::NOP => {}
            Op::ORA => {
                self.check_negative(operand);
                self.check_zero(operand);

                self.a = self.a | operand;
            }
            Op::PHA => { self.push(self.a); }
            Op::PHP => { self.push(self.flags.bits); }
            Op::PLA => { self.a = self.pull().into(); }
            Op::PLP => { self.flags.bits = self.pull(); }
            Op::ROL => {
                let temp = ((operand as u16) << 1) | (self.flags.bits & Flags::C.bits) as u16;

                self.flags.set(Flags::C, temp & 0xFF00 != 0x0000);
                self.flags.set(Flags::Z, temp & 0x00FF == 0x0000);
//                    self.flags.set(Flags::N, ( (temp ^ self.a)) as u16 & (temp ^ value) as u16 & 0x0080) != 0x0000);
                self.flags.set(Flags::N, temp & 0x0080 != 0x0000);

                match addr_mode {
                    AddrMode::Impl => self.a = (temp & 0x00FF) as u8,
                    _ => self.bus.write(dest_addr, (temp & 0x00FF) as u8)
                }
            }
            Op::ROR => {
                let temp = ((operand as u16) << 1) | (self.flags.bits & Flags::C.bits) as u16;

                let temp = ((self.flags.bits & Flags::C.bits) as u8) << 7 | (operand >> 1);

                self.flags.set(Flags::C, temp as u16 & 0xFF00 != 0x0000);
                self.flags.set(Flags::Z, temp as u16 & 0x00FF == 0x0000);
//                    self.flags.set(Flags::N, ( (temp ^ self.a)) as u16 & (temp ^ value) as u16 & 0x0080) != 0x0000);
                self.flags.set(Flags::N, temp & 0x0080 != 0x0000);

                match addr_mode {
                    AddrMode::Impl => self.a = temp & 0x00FF,
                    _ => self.bus.write(dest_addr, temp & 0x00FF)
                }
            }
            Op::RTI => {
                self.flags.bits = self.pull();

                let lo = self.pull();
                let hi = self.pull();
                self.pc = u16::from_le_bytes([lo, hi]);
            }
            Op::RTS => {
                let lo = self.pull();
                let hi = self.pull();
                self.pc = u16::from_le_bytes([lo, hi]).wrapping_add(0x0001);
            }
            Op::SBC => {
                let value = operand ^ 0x00FF;

                // Notice this is exactly the same as addition from here!
                let temp = self.a + value + (self.flags.bits & Flags::C.bits) as u8;
                self.flags.set(Flags::C, temp as u16 & 0xFF00 != 0x0000);
                self.flags.set(Flags::Z, temp as u16 & 0x00FF == 0x0000);
//                    self.flags.set(Flags::N, ( (temp ^ self.a)) as u16 & (temp ^ value) as u16 & 0x0080) != 0x0000);
                self.flags.set(Flags::N, temp & 0x0080 != 0x0000);
                self.a = temp & 0x00FF;
            }
            Op::SEC => { self.flags.set(Flags::C, false); }
            Op::SED => { self.flags.set(Flags::D, false); }
            Op::SEI => { self.flags.set(Flags::I, false); }
            Op::STA => { self.bus.write(dest_addr, self.a); }
            Op::STX => { self.bus.write(dest_addr, self.x); }
            Op::STY => { self.bus.write(dest_addr, self.y); }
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
            Op::XXX => { self.is_halted = true; }
        }
    }

    fn fetch_operand(&mut self, addr_mode: AddrMode) -> (u8, u16) {
        match addr_mode {
            AddrMode::Impl => {
                (0xEE, 0xDEAD)
            }
            AddrMode::A => {
                let byte = self.a;
                (byte, 0xDEAD)
            }
            AddrMode::Imm => {
                let byte = self.fetch_next_byte();
                (byte, 0xDEAD)
            }
            AddrMode::Abs => {
                let hi = self.fetch_next_byte();
                let low = self.fetch_next_byte();

                let addr = u16::from_le_bytes([low, hi]);
                let byte = self.bus.read(addr);

                (byte, addr)
            }
            AddrMode::AbsX => {
                let hi = self.fetch_next_byte();
                let low = self.fetch_next_byte();

                let (addr, page_crossed) = low.overflowing_add(self.x);

                let page = if page_crossed {
                    hi + 1
                } else {
                    hi
                };

                if page_crossed { self.cycles_left += 1 }

                let addr = u16::from_le_bytes([addr, page]);
                let byte = self.bus.read(addr);

                (byte, addr)
            }
            AddrMode::AbsY => {
                let hi = self.fetch_next_byte();
                let low = self.fetch_next_byte();

                let (addr, page_crossed) = low.overflowing_add(self.y);

                let page = if page_crossed {
                    hi + 1
                } else {
                    hi
                };

                if page_crossed { self.cycles_left += 1 }

                let addr = u16::from_le_bytes([addr, page]);
                let byte = self.bus.read(addr);

                (byte, addr)
            }
            AddrMode::Ind => {
                let hi = self.fetch_next_byte();
                let low = self.fetch_next_byte();

                let addr = u16::from_le_bytes([low, hi]);

                let low = self.bus.read(addr);
                let hi = self.bus.read(addr + 0x01);

                let addr = u16::from_le_bytes([low, hi]);
                let byte = self.bus.read(addr);
                (byte, addr)
            }
            AddrMode::IndX => {
                let low = self.fetch_next_byte();

                let (addr, _) = low.overflowing_add(self.x);

                let addr = u16::from_le_bytes([addr, 0x00]);

                let low = self.bus.read(addr);
                let hi = self.bus.read(addr + 0x01);

                let addr = u16::from_le_bytes([low, hi]);
                let byte = self.bus.read(addr);

                (byte, addr)
            }
            AddrMode::YInd => {
                let low = self.fetch_next_byte();

                let addr = u16::from_le_bytes([low, 0x00]);

                let low = self.bus.read(addr);
                let hi = self.bus.read(addr + 0x01);

                let (addr, page_crossed) = low.overflowing_add(self.y);

                let page = if page_crossed {
                    hi + 1
                } else {
                    hi
                };

                let addr = u16::from_le_bytes([addr, page]);
                let byte = self.bus.read(addr);

                if page_crossed { self.cycles_left += 1 }

                (byte, addr)
            }
            AddrMode::Rel => {
                unimplemented!();
            }
            AddrMode::Zpg => {
                let low = self.fetch_next_byte();

                let addr = u16::from_le_bytes([low, 0x00]);
                let byte = self.bus.read(addr);

                (byte, addr)
            }
            AddrMode::ZpgX => {
                let low = self.fetch_next_byte();

                let (addr, _) = low.overflowing_add(self.x);

                let addr = u16::from_le_bytes([addr, 0x00]);
                let byte = self.bus.read(addr);

                (byte, addr)
            }
            AddrMode::ZpgY => {
                let low = self.fetch_next_byte();

                let (addr, _) = low.overflowing_add(self.y);

                let addr = u16::from_le_bytes([addr, 0x00]);
                let byte = self.bus.read(addr);

                (byte, addr)
            }
        }
    }

    fn jump(&mut self, jump_addr: u16) {
        self.cycles_left += 1;

        if jump_addr & 0xFF00 != self.pc & 0xFF00 {
            self.cycles_left += 1;
        }

        self.pc = jump_addr;
    }

    fn fetch_next_byte(&mut self) -> u8 {
        let byte = self.bus.read(self.pc);
        self.pc = self.pc.wrapping_add(1);
        byte
    }

    fn handle_interrupt(&mut self, addr: u16) {
        self.push(self.pc.to_le_bytes()[0]);
        self.push(self.pc.to_le_bytes()[1]);
        self.push(self.flags.bits);

        let lo = self.bus.read(addr);
        let hi = self.bus.read(addr);
        self.pc = u16::from_le_bytes([lo, hi]);
        self.cycles_left += 7;
    }

    fn push(&mut self, byte: u8) {
        let addr = 0x0100 + self.sp as u16;
        self.sp.wrapping_sub(1);
        self.bus.write(addr, byte);
    }

    fn pull(&mut self) -> u8 {
        self.sp.wrapping_add(1);
        let addr = 0x0100 + self.sp as u16;
        let byte = self.bus.read(addr);
        byte
    }

    fn check_negative(&mut self, op: u8) {
        self.flags.set(Flags::N, op & 0b10000000 == 0b10000000)
    }

    fn check_zero(&mut self, op: u8) {
        self.flags.set(Flags::Z, op == 0x00)
    }
}

#[cfg(test)]
mod test {
    use std::io::Write;

    use super::*;

    struct VecMemory([u8; VecMemory::SIZE]);

    impl VecMemory {
        const SIZE: usize = std::u16::MAX as usize + 1;

        fn new() -> Self {
            Self([0x00; VecMemory::SIZE])
        }

        fn write_slice(&mut self, addr: u16, bytes: &[u8]) {
            (&mut self.0[addr as usize..]).write(bytes);
        }
    }

    impl Addressable for VecMemory {
        fn read(&self, addr: u16) -> u8 {
            self.0[addr as usize]
        }

        fn write(&mut self, addr: u16, byte: u8) {
            self.0[addr as usize] = byte;
        }
    }

    #[test]
    fn simple_load_store() {
        let mut ram = VecMemory::new();

        ram.write_slice(0x0000, &[
            /* LDA #$01  */ 0xA9, 0x01,
            /* STA $0200 */ 0x8D, 0x00, 0x02,
            /* LDA $CAFE */ 0xAD, 0xFE, 0xCA,
            /* STA $0201 */ 0x8D, 0x01, 0x02,
            /* LDA #$08  */ 0xA9, 0x08,
            /* STA $0202 */ 0x8D, 0x02, 0x02,
            /* BRK       */ 0x00,
        ]);

        ram.write(0xCAFE, 0xEF);

        let mut cpu = Mos6502::new(&mut ram);

        while !cpu.is_halted {
            cpu.tick();
        };

        assert_eq!(ram.read(0xCAFE), 0xEF);
        assert_eq!(ram.read(0x0200), 0x01);
        assert_eq!(ram.read(0x0201), 0xEF);
    }

    #[test]
    fn nestest() {
        let mut ram = VecMemory::new();

        ram.write_slice(0x0000, include_bytes!("test_roms/nestest/nestest.nes"));

        let mut cpu = Mos6502::new(&mut ram);

        cpu.pc = 0xC000;

        for _ in 0..100 {
            cpu.tick();
        };

        // http://www.qmtpro.com/~nes/misc/nestest.txt
        let err_reg_1 = ram.read(0x0003);
        let err_reg_2 = ram.read(0x0002);

        if err_reg_1 != 0x00 || err_reg_2 != 0x00 {
            panic!("Error running NES CPU test. Error registers: 0x0002: 0x{:02x}, 0x0003: 0x{:02x}", err_reg_1, err_reg_2)
        }
    }
}
