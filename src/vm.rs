pub mod persist;
pub mod register;
pub mod opcode;
pub mod vectormath;
pub mod modules;

use core::f32;
use core::fmt::{Debug, Display};
use std::{
    collections::{HashMap, VecDeque}, sync::Arc
};
use std::iter::Iterator;
use serde::{
    de::{self, Visitor}, ser::{self, SerializeStruct, Serializer}, Deserialize, Serialize
};
use rand::Rng;
use register::VMRegister;
use opcode::{ Opcode, VMError, RegIndex, Swizzle };
use vectormath::{
    Lerp,
    Point2,
};
pub use persist::{write_persist, read_persist, PersistValue};
pub use modules::{
    FlightModule,
    ModuleBank,
    NavModule,
    RadModule,
    VMConsts,
};

const VM_INIT_USER_COUNT: usize = 128;
const VM_INIT_PROC_COUNT: usize = 128;
pub const MEM_PRIV_NV_START: u16 = 0x0040;
pub const MEM_PRIV_NV_START_U: usize = MEM_PRIV_NV_START as usize;
pub const MEM_PRIV_NVT_END: u16 = 0x0100;
pub const MEM_PRIV_NV_END: u16 = 0x0300;
pub const MEM_PRIV_NV_SIZE: usize = 192;
pub const MEM_PRIV_IO_START: u16 = 0x0300;
pub const MEM_PRIV_IO_END: u16 = 0x0400;
pub const MEM_PRIV_RA_START: u16 = 0x400;
pub const MEM_PRIV_RA_END: u16 = 0x800;
pub const MEM_PRIV_V_START: u16 = 0x800;
pub const MEM_PRIV_V_END: u16 = 0x1000;
pub const MEM_PRIV_AREA_END: u16 = 0x1000;
pub const MEM_SHARED_START: u16 = 0x1000;
pub const MEM_SHARED_SIZE: u16 = 0x2000;
pub const MEM_SHARED_END: u16 = MEM_SHARED_START + MEM_SHARED_SIZE;
pub const MEM_SHARED_START_U: usize = MEM_SHARED_START as usize;
pub const MEM_SHARED_SIZE_U: usize = MEM_SHARED_SIZE as usize;
pub const MEM_BLOCK_WORDS: usize = 0x200usize;
pub const MEM_BLOCK_SIZE: usize = 256;
pub const MEM_BLOCK_START: usize = 0x10;
pub const MEM_BLOCK_END: usize = MEM_BLOCK_START + MEM_BLOCK_SIZE;
const MARGIN: f32 = 16.0;
const SPACE_WIDTH: f32 = 1920.0;
const SPACE_HEIGHT: f32 = 1080.0;
const HALF_SPACE_WIDTH: f32 = SPACE_WIDTH * 0.5 + MARGIN;
const HALF_SPACE_HEIGHT: f32 = SPACE_HEIGHT * 0.5 + MARGIN;
const RIGHT_EDGE: f32 = SPACE_WIDTH + MARGIN * 2.0;
const BOTTOM_EDGE: f32 = SPACE_HEIGHT + MARGIN * 2.0;
const WORD_DELAY_PRIV_TO_SHARED: u32 = 64;
const WORD_DELAY_SHARED_TO_PRIV: u32 = 16;

fn evil_point_wrapping_diff_function(a:Point2, b:Point2) -> Point2 {
    Point2 {
        x: ((a.x - b.x) + HALF_SPACE_WIDTH + RIGHT_EDGE) % RIGHT_EDGE - HALF_SPACE_WIDTH,
        y: ((a.y - b.y) + HALF_SPACE_HEIGHT + BOTTOM_EDGE) % BOTTOM_EDGE - HALF_SPACE_HEIGHT,
    }
}

fn inc_addr(addr: u16) -> u16 {
    let next = addr.wrapping_add(1);
    if addr < MEM_PRIV_NV_END {
        if next >= MEM_PRIV_NV_END { MEM_PRIV_NV_START } else { next }
    } else if addr < MEM_PRIV_IO_END {
        if next >= MEM_PRIV_IO_END { MEM_PRIV_IO_START } else { next }
    } else if addr < MEM_PRIV_RA_END {
        if next >= MEM_PRIV_RA_END { MEM_PRIV_RA_START } else { next }
    } else if addr < MEM_PRIV_V_END {
        if next >= MEM_PRIV_V_END { MEM_PRIV_V_START } else { next }
    } else if addr < MEM_SHARED_END {
        if next >= MEM_SHARED_END { MEM_SHARED_START } else { next }
    } else {
        MEM_SHARED_START
    }
}

fn is_priv_mem(addr: u16) -> bool {
    addr < MEM_PRIV_AREA_END
}
fn is_nta_mem(addr: u16) -> bool {
    addr >= MEM_PRIV_NV_END && addr < MEM_PRIV_AREA_END
}
fn is_shared_mem(addr: u16) -> bool {
    addr >= MEM_PRIV_AREA_END
}

#[derive(Debug, Serialize, Deserialize, PartialEq, Eq)]
enum DeferredOp {
    DelayLoad(u8, RegIndex),
    DelayStore(u8),
    WriteBack(RegIndex),
    WriteBack2(RegIndex, RegIndex),
}

#[derive(Debug, Serialize, Deserialize, PartialEq, Eq, Clone, Copy)]
pub enum MemoryProtect {
    Off = 0,
    ReadOnly = 1,
    ReadZero = 2,
    AccessException = 3,
}
impl From<u16> for MemoryProtect {
    fn from(value: u16) -> Self {
        match value & 3 {
            0 => Self::Off,
            1 => Self::ReadOnly,
            2 => Self::ReadZero,
            3 => Self::AccessException,
            _ => unreachable!("MemoryProtect")
        }
    }
}
impl Default for MemoryProtect {
    fn default() -> Self { Self::Off }
}

#[derive(Debug, Default, PartialEq, Eq)]
pub struct VMProtections {
    pub pma_from_nta: MemoryProtect,
    pub pma_from_sma: MemoryProtect,
    pub nta_from_sma: MemoryProtect,
    pub reg_saves: bool,
    pub core_control: bool,
    pub in_pma: bool, // PC in private mem
    pub in_nta: bool, // PC in private mem, but not thread private
    pub in_shared: bool, // PC in shared mem
    pub exec_halt_inval: bool,
    pub exec_sleep: bool,
}

impl From<u16> for VMProtections {
    fn from(value: u16) -> Self {
        Self {
            pma_from_nta: MemoryProtect::from(value >> 0),
            pma_from_sma: MemoryProtect::from(value >> 2),
            nta_from_sma: MemoryProtect::from(value >> 4),
            reg_saves:       0 != value & (1<<6),
            core_control:    0 != value & (1<<7),
            in_pma:          0 != value & (1<<8),
            in_nta:          0 != value & (1<<9),
            in_shared:       0 != value & (1<<10),
            exec_halt_inval: 0 != value & (1<<12),
            exec_sleep:      0 != value & (1<<13),
        }
    }
}

impl VMProtections {
    pub fn to_u16(&self) -> u16 {
        ((self.pma_from_nta as u16) << 0)
        | ((self.pma_from_sma as u16) << 2)
        | ((self.nta_from_sma as u16) << 4)
        | if self.reg_saves       {1<<6} else {0}
        | if self.core_control    {1<<7} else {0}
        | if self.in_pma          {1<<8} else {0}
        | if self.in_nta          {1<<9} else {0}
        | if self.in_shared       {1<<10} else {0}
        | if self.exec_halt_inval {1<<12} else {0}
        | if self.exec_sleep      {1<<13} else {0}
    }
}
impl ser::Serialize for VMProtections {
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where S: Serializer {
        serializer.serialize_u16(self.to_u16())
    }
}
impl<'de> de::Deserialize<'de> for VMProtections {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where D: de::Deserializer<'de> {
        struct Visit;
        impl<'de> de::Visitor<'de> for Visit {
            type Value = VMProtections;
            fn expecting(&self, formatter: &mut std::fmt::Formatter) -> std::fmt::Result {
                write!(formatter, "an integer containing protection bitflags")
            }
            fn visit_i64<E>(self, v: i64) -> Result<Self::Value, E>
                where E: de::Error, {
                Ok(VMProtections::from(v as u16))
            }
            fn visit_u64<E>(self, v: u64) -> Result<Self::Value, E>
                where E: de::Error, {
                Ok(VMProtections::from(v as u16))
            }
        }
        deserializer.deserialize_u16(Visit)
    }
}

pub fn default_module_selects() -> [u16; 7] {
    [0x1000, 0x1001, 0, 0x4000, 0x4040, 0x4050, 0x4051]
}
pub fn default_except_register() -> VMRegister {
    VMRegister{x:MEM_PRIV_IO_START + 0x08, y:0, z:0, w:0}
}

#[derive(Debug, Serialize, Deserialize, PartialEq)]
pub struct WaveProc {
    pub cval: [VMRegister; 8],
    pub reg: [VMRegister; 7],
    pub ins_ptr: VMRegister,
    #[serde(deserialize_with = "deserialize_vmproc_mem", serialize_with = "serialize_vmproc_mem")]
    pub priv_mem: [u16; MEM_PRIV_NV_SIZE],
    pub sleep_for: u32,
    lval: VMRegister,
    rval: VMRegister,
    defer: Option<DeferredOp>,
    #[serde(default)]
    pub core_id: u16,
    #[serde(default)]
    pub current_ins_addr: u16,
    #[serde(default)]
    pub is_running: bool,
    #[serde(default)]
    pub save_ri: VMRegister,
    #[serde(default = "default_except_register")]
    pub save_except: VMRegister,
    #[serde(default)]
    pub bank1_select: u16,
    #[serde(default)]
    pub protect: VMProtections,
    #[serde(default = "default_module_selects")]
    pub mod_selects: [u16; 7],
    #[serde(default)]
    pub con_store: VMConsts,
}

fn serialize_vmproc_mem<S>(value: &[u16; MEM_PRIV_NV_SIZE], serializer: S) -> Result<S::Ok, S::Error> where S: Serializer {
    let v: &[u8; MEM_PRIV_NV_SIZE * 2] = unsafe { std::mem::transmute(value) };
    serializer.serialize_bytes(v)
}
fn deserialize_vmproc_mem<'de, D>(deserializer: D) -> Result<[u16; MEM_PRIV_NV_SIZE], D::Error>
    where D: de::Deserializer<'de> {
    struct LoadMem;
    impl<'de> Visitor<'de> for LoadMem {
        type Value = [u16; MEM_PRIV_NV_SIZE];
        fn expecting(&self, formatter: &mut std::fmt::Formatter) -> std::fmt::Result {
            write!(formatter, "array of bytes")
        }
        fn visit_bytes<E>(self, v: &[u8]) -> Result<Self::Value, E>
            where E: de::Error {
            let mut out = [0u16; MEM_PRIV_NV_SIZE];
            for (index, block) in v.chunks(2).enumerate() {
                if index >= out.len() { break }
                if block.len() == 2 { out[index] = (block[0] as u16) | ((block[1] as u16) << 8); }
                else if block.len() == 1 { out[index] = block[0] as u16; }
            }
            Ok(out)
        }
        fn visit_seq<A>(self, mut seq: A) -> Result<Self::Value, A::Error>
            where A: de::SeqAccess<'de> {
            let mut out = [0u16; MEM_PRIV_NV_SIZE];
            let mut index = 0;
            while let Some(elem) = seq.next_element()? {
                out[index] = elem;
                index += 1;
                if index >= out.len() { break }
            }
            Ok(out)
        }
    }
    deserializer.deserialize_bytes(LoadMem)
}

impl Display for WaveProc {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        if self.sleep_for > 0 {
            write!(f, "SLEEP {}", self.sleep_for)?
        } else if let Some(defer) = &self.defer {
            write!(f, "DEFER {:?}", defer)?
        } else {
            f.write_str(if self.is_running {"RUN "} else {"HALT"})?
        }
        write!(f, "ria={:4x}", self.ins_ptr.x)
    }
}

pub struct Cycle<'v> {
    vm: &'v mut SimulationVM,
    user: *mut VMUser,
}

impl WaveProc {
    fn new(proc_id: u16) -> Self {
        Self {
            cval: [
                VMRegister::default(),
                VMRegister::default(),
                VMRegister::default(),
                VMRegister::default(),
                VMRegister{x:1, y:1, z:1, w:1},
                VMRegister{x:0b1_1111, y:0b11_1111, z:0b1_1111, w:0},
                VMRegister{x:11, y:5, z:0, w:0},
                VMRegister{
                    x:MEM_SHARED_START, y:MEM_PRIV_NV_START,
                    z:MEM_PRIV_IO_START, w:MEM_PRIV_IO_START + 0x08},
            ],
            lval: VMRegister::default(),
            rval: VMRegister::default(),
            core_id: (proc_id & 0xff) + 1,
            defer: None,
            reg: [VMRegister::default(); 7],
            ins_ptr: VMRegister{x:MEM_PRIV_NV_START, y:0, z:0, w:0}, // reg15.x is instruction pointer
            priv_mem: [0; MEM_PRIV_NV_SIZE],
            sleep_for: 0,
            is_running: false,
            current_ins_addr: 0,
            bank1_select: 0,
            save_ri: VMRegister::default(),
            save_except: default_except_register(),
            protect: VMProtections::default(),
            mod_selects: default_module_selects(),
            con_store: VMConsts::default(),
        }
    }

    pub fn load_from_persist(value: PersistValue) -> Option<Self> {
        let PersistValue::Map(mapping) = value else {
            return None
        };
        let mut cval: [VMRegister; 8] = [VMRegister::default(); 8];
        let mut reg: [VMRegister; 7] = [VMRegister::default(); 7];
        let mut ins_ptr: VMRegister = VMRegister::default();
        let mut priv_mem: [u16; MEM_PRIV_NV_SIZE] = [0; _];
        let mut sleep_for: u32 = 0;
        let mut lval: VMRegister = VMRegister::default();
        let mut rval: VMRegister = VMRegister::default();
        let mut defer: Option<DeferredOp> = None;
        let mut core_id: u16 = 0;
        let mut current_ins_addr: u16 = 0;
        let mut is_running: bool = false;
        let mut save_ri: VMRegister = VMRegister::default();
        let mut save_except: VMRegister = default_except_register();
        let mut bank1_select: u16 = 0;
        let mut protect: VMProtections = VMProtections::default();
        let mut mod_selects: [u16; 7] = default_module_selects();
        let mut con_store: VMConsts = VMConsts::default();
        for (key, value) in mapping {
            match key.as_str()? {
                "cval" => {
                    let PersistValue::Sequence(value) = value else {
                        panic!("expect Sequence!")
                    };
                    for (index, reg) in cval.iter_mut().enumerate() {
                        let Some(v) = value.get(index) else { break };
                        *reg = v.try_into().expect("Register");
                    }
                }
                "reg" => {
                    let PersistValue::Sequence(value) = value else {
                        panic!("expect Sequence!")
                    };
                    for (index, reg) in reg.iter_mut().enumerate() {
                        let Some(v) = value.get(index) else { break };
                        *reg = v.try_into().expect("Register");
                    }
                }
                "ins_ptr" => { ins_ptr = value.deserialize_into().unwrap(); }
                "priv_mem" => {
                    priv_mem = deserialize_vmproc_mem(value).expect("priv_mem");
                }
                "sleep_for" => { sleep_for = value.as_u32().unwrap(); }
                "lval" => { lval = value.deserialize_into().unwrap(); }
                "rval" => { rval = value.deserialize_into().unwrap(); }
                "defer" => {
                    defer = Option::deserialize(value)
                        .expect("something");
                }
                "core_id" => { core_id = value.as_u16().unwrap(); }
                "current_ins_addr" => { current_ins_addr = value.as_u16().unwrap(); }
                "is_running" => { is_running = value.as_bool().unwrap(); }
                "save_ri" => { save_ri = value.deserialize_into().unwrap(); }
                "save_except" => { save_except = value.deserialize_into().unwrap(); }
                "bank1_select" => { bank1_select = value.as_u16().unwrap(); }
                "protect" => { protect = VMProtections::from(value.as_u16().unwrap()); }
                "mod_selects" => {
                    let PersistValue::Sequence(value) = value else {
                        panic!("expect Sequence!")
                    };
                    for (index, elem) in mod_selects.iter_mut().enumerate() {
                        let Some(v) = value.get(index) else { break };
                        *elem = v.as_u16().unwrap();
                    }
                }
                "con_store" => { con_store = value.deserialize_into().unwrap(); }
                _ => unimplemented!("WaveProc key: {key:?}"),
            }
        }
        Some(WaveProc {
            cval,
            reg,
            ins_ptr,
            priv_mem,
            sleep_for,
            lval,
            rval,
            defer,
            core_id,
            current_ins_addr,
            is_running,
            save_ri,
            save_except,
            bank1_select,
            protect,
            mod_selects,
            con_store,
        })
    }

    fn reg_index_mut(&mut self, index: RegIndex) -> Option<&mut VMRegister> {
        match index {
            RegIndex::C0 | RegIndex::C1 | RegIndex::C2 | RegIndex::C3
            | RegIndex::C4 | RegIndex::C5 | RegIndex::C6 | RegIndex::C7
                => None,
            RegIndex::R0 => Some(&mut self.reg[0]),
            RegIndex::R1 => Some(&mut self.reg[1]),
            RegIndex::R2 => Some(&mut self.reg[2]),
            RegIndex::R3 => Some(&mut self.reg[3]),
            RegIndex::R4 => Some(&mut self.reg[4]),
            RegIndex::R5 => Some(&mut self.reg[5]),
            RegIndex::R6 => Some(&mut self.reg[6]),
            RegIndex::Ri => Some(&mut self.ins_ptr),
        }
    }
    fn reg_index_priv_mut(&mut self, index: RegIndex) -> &mut VMRegister {
        match index {
            RegIndex::C0 => &mut self.cval[0],
            RegIndex::C1 => &mut self.cval[1],
            RegIndex::C2 => &mut self.cval[2],
            RegIndex::C3 => &mut self.cval[3],
            RegIndex::C4 => &mut self.cval[4],
            RegIndex::C5 => &mut self.cval[5],
            RegIndex::C6 => &mut self.cval[6],
            RegIndex::C7 => &mut self.cval[7],
            RegIndex::R0 => &mut self.reg[0],
            RegIndex::R1 => &mut self.reg[1],
            RegIndex::R2 => &mut self.reg[2],
            RegIndex::R3 => &mut self.reg[3],
            RegIndex::R4 => &mut self.reg[4],
            RegIndex::R5 => &mut self.reg[5],
            RegIndex::R6 => &mut self.reg[6],
            RegIndex::Ri => &mut self.ins_ptr,
        }
    }
    fn reg_index(&self, index: RegIndex) -> &VMRegister {
        match index {
            RegIndex::C0 => &self.cval[0],
            RegIndex::C1 => &self.cval[1],
            RegIndex::C2 => &self.cval[2],
            RegIndex::C3 => &self.cval[3],
            RegIndex::C4 => &self.cval[4],
            RegIndex::C5 => &self.cval[5],
            RegIndex::C6 => &self.cval[6],
            RegIndex::C7 => &self.cval[7],
            RegIndex::R0 => &self.reg[0],
            RegIndex::R1 => &self.reg[1],
            RegIndex::R2 => &self.reg[2],
            RegIndex::R3 => &self.reg[3],
            RegIndex::R4 => &self.reg[4],
            RegIndex::R5 => &self.reg[5],
            RegIndex::R6 => &self.reg[6],
            RegIndex::Ri => &self.ins_ptr,
        }
    }
    fn dump(&self) {
        println!("VM is {}", if self.is_running { "running" } else { "halted" });
        let mut ri = 0u32;
        let mut mi = 0usize;
        for rc in self.cval.chunks_exact(2) {
            println!("VM c{}: {}  c{}: {}  {:02x}: {}", ri, rc[0], ri + 1, rc[1],
                mi + MEM_PRIV_NV_START_U, Opcode::parse(self.priv_mem[mi]));
            ri += 2;
            mi += 1;
        }
        ri = 0;
        for rc in self.reg.chunks_exact(2) {
            println!("VM r{}: {}  r{}: {}  {:02x}: {}", ri, rc[0], ri + 1, rc[1],
                mi + MEM_PRIV_NV_START_U, Opcode::parse(self.priv_mem[mi]));
            ri += 2;
            mi += 1;
        }
        println!("VM r6: {}  ri: {}  {:02x}: {}", self.reg[6], self.ins_ptr,
            mi + MEM_PRIV_NV_START_U, Opcode::parse(self.priv_mem[mi]));
        mi += 1;
        for (mc, m) in self.priv_mem.chunks_exact(8).enumerate() {
            println!("VM m{:03x}: {:04x} {:04x} {:04x} {:04x} {:04x} {:04x} {:04x} {:04x}     {:02x}: {}",
                MEM_PRIV_NV_START_U + mc * 8, m[0], m[1], m[2], m[3], m[4], m[5], m[6], m[7],
                mi + MEM_PRIV_NV_START_U, Opcode::parse(self.priv_mem[mi]));
            mi += 1;
        }
    }
    fn read_mem(&mut self, ctx: &mut Cycle, addr: u16) -> u16 {
        match addr {
            0..0x40 => self.reg_index((addr >> 2).into()).index(addr as u8),
            MEM_PRIV_NV_START..MEM_PRIV_NVT_END =>
                self.priv_mem[addr as usize - MEM_PRIV_NV_START_U],
            MEM_PRIV_NVT_END..MEM_PRIV_NV_END => {
                let bank = self.bank1_select as usize;
                if bank >= MEM_BLOCK_START && bank < MEM_BLOCK_END {
                    let bank_index = bank - MEM_BLOCK_START;
                    unsafe {
                        let user = &mut *ctx.user;
                        if bank_index >= user.mem_blocks.len() {
                            user.mem_blocks.resize_with(bank_index + 1, || MemoryBlock::default());
                        }
                        user.mem_blocks[bank_index].mem[addr as usize - MEM_PRIV_NVT_END as usize]
                    }
                } else { 0 }
            }
            MEM_PRIV_IO_START..MEM_PRIV_IO_END =>
                read_io(self, ctx, addr - MEM_PRIV_IO_START),
            MEM_PRIV_RA_START..MEM_PRIV_RA_END => 0,
            MEM_PRIV_V_START..MEM_PRIV_V_END => 0,
            MEM_SHARED_START..MEM_SHARED_END =>
                ctx.vm.memory[(addr as usize).wrapping_sub(MEM_SHARED_START_U)].0,
            _ => 0
        }
    }
    fn write_mem(&mut self, ctx: &mut Cycle, addr: u16, value: u16) {
        match addr {
            0..0x40 =>
            if let Some(reg) = self.reg_index_mut((addr >> 2).into()) {
                *reg.index_mut(addr as u8) = value;
            },
            MEM_PRIV_NV_START..MEM_PRIV_NVT_END => {
                self.priv_mem[addr as usize - MEM_PRIV_NV_START_U] = value;
            }
            MEM_PRIV_NVT_END..MEM_PRIV_NV_END => {
                let bank = self.bank1_select as usize;
                if bank >= MEM_BLOCK_START && bank < MEM_BLOCK_END {
                    let bank_index = bank - MEM_BLOCK_START;
                    unsafe {
                        let user = &mut *ctx.user;
                        if bank_index >= user.mem_blocks.len() {
                            user.mem_blocks.resize_with(bank_index + 1, || MemoryBlock::default());
                        }
                        user.mem_blocks[bank_index].mem[addr as usize - MEM_PRIV_NVT_END as usize] = value;
                    }
                }
            }
            MEM_PRIV_IO_START..MEM_PRIV_IO_END => {
                write_io(self, ctx, addr - MEM_PRIV_IO_START, value);
            }
            MEM_PRIV_RA_START..MEM_PRIV_RA_END => {
            }
            MEM_PRIV_V_START..MEM_PRIV_V_END => {
            }
            MEM_SHARED_START..MEM_SHARED_END => {
                ctx.vm.memory[(addr as usize).wrapping_sub(MEM_SHARED_START_U)].0 = value;
            }
            _ => {}
        }
    }

    fn exception(&mut self, failure_flavour: VMError) -> Result<(), VMError> {
        self.save_ri = self.ins_ptr;
        self.protect.in_pma = false;
        self.ins_ptr = self.save_except;
        self.save_except = default_except_register();
        if self.ins_ptr.x >= MEM_PRIV_IO_START
            && self.ins_ptr.x < MEM_PRIV_IO_START + 0x20 {
            return Err(failure_flavour)
        }
        return Ok(())
    }

    fn cycle(&mut self, ctx: &mut Cycle) -> Result<(), VMError> {
        if self.sleep_for > 0 {
            self.sleep_for -= 1;
            return Ok(())
        }
        if let Some(op) = self.defer.take() {
            let is_nta_exec = is_nta_mem(self.current_ins_addr);
            let is_shared_exec = is_shared_mem(self.current_ins_addr);
            #[cfg(test)]
            eprintln!("Deferred: {:x?} {} {}", op, self.lval, self.rval);
            match match op {
                DeferredOp::DelayLoad(mut stage, result) => 'op:{
                    debug_assert!(stage != 0);
                    let addr =
                        if 0 != stage & 1 { self.lval.x } else
                        if 0 != stage & 2 { self.lval.y } else
                        if 0 != stage & 4 { self.lval.z } else
                        if 0 != stage & 8 { self.lval.w } else {0};
                    // access permission and delay
                    let (delay, access) =
                    if is_shared_exec == is_shared_mem(addr) {
                        if 0x40 != (stage & 0xc0) {
                            if 0 != stage & 1 { self.rval.x = self.read_mem(ctx, self.lval.x); }
                            if 0 != stage & 2 { self.rval.y = self.read_mem(ctx, self.lval.y); }
                            if 0 != stage & 4 { self.rval.z = self.read_mem(ctx, self.lval.z); }
                            if 0 != stage & 8 { self.rval.w = self.read_mem(ctx, self.lval.w); }
                            break 'op Ok(Some(result))
                        }
                        (0, MemoryProtect::Off)
                    } else if is_shared_exec {
                        if is_nta_mem(addr) {
                            (WORD_DELAY_PRIV_TO_SHARED, self.protect.nta_from_sma)
                        } else if is_priv_mem(addr) {
                            (WORD_DELAY_PRIV_TO_SHARED, self.protect.pma_from_sma)
                        } else {
                            unimplemented!("unknown SMA access domain in DelayLoad");
                        }
                    } else if is_nta_exec {
                        if is_priv_mem(addr) {
                            (1, self.protect.pma_from_nta)
                        } else {
                            (WORD_DELAY_SHARED_TO_PRIV, MemoryProtect::Off)
                        }
                    } else { // private exec (probably)
                        if is_shared_mem(addr) { // from shared
                            (WORD_DELAY_SHARED_TO_PRIV, self.protect.pma_from_sma)
                        } else { // from NTA
                            (1, self.protect.pma_from_nta)
                        }
                    };
                    self.sleep_for = delay;
                    if 0 == stage & 0x80 { // Init pre-load delay (if any)
                        break 'op Err(DeferredOp::DelayLoad(stage | 0x80, result))
                    }
                    let mem_val =
                    match access {
                        MemoryProtect::Off
                        | MemoryProtect::ReadOnly => self.read_mem(ctx, addr),
                        MemoryProtect::ReadZero => 0,
                        MemoryProtect::AccessException => {
                            self.ins_ptr.x = self.current_ins_addr;
                            return self.exception(VMError::TempestH)
                        }
                    };
                    if 0 != stage & 1 { self.rval.x = mem_val; stage &= !1; } else
                    if 0 != stage & 2 { self.rval.y = mem_val; stage &= !2; } else
                    if 0 != stage & 4 { self.rval.z = mem_val; stage &= !4; } else
                    if 0 != stage & 8 { self.rval.w = mem_val; stage &= !8; }
                    else { break 'op Ok(Some(result)) }
                    Err(DeferredOp::DelayLoad(stage, result))
                }
                DeferredOp::DelayStore(mut stage) => 'op:{
                    let addr =
                        if 0 != stage & 1 { self.lval.x } else
                        if 0 != stage & 2 { self.lval.y } else
                        if 0 != stage & 4 { self.lval.z } else
                        if 0 != stage & 8 { self.lval.w } else {0};
                    // access permission and delay
                    let (delay, access) =
                    if is_shared_exec == is_shared_mem(addr) {
                        if 0x40 != (stage & 0xc0) {
                            if 0 != stage & 1 { self.write_mem(ctx, self.lval.x, self.rval.x); }
                            if 0 != stage & 2 { self.write_mem(ctx, self.lval.y, self.rval.y); }
                            if 0 != stage & 4 { self.write_mem(ctx, self.lval.z, self.rval.z); }
                            if 0 != stage & 8 { self.write_mem(ctx, self.lval.w, self.rval.w); }
                            break 'op Ok(None)
                        }
                        (0, MemoryProtect::Off)
                    } else if is_shared_exec {
                        if is_nta_mem(addr) {
                            (WORD_DELAY_SHARED_TO_PRIV, self.protect.nta_from_sma)
                        } else if is_priv_mem(addr) {
                            (WORD_DELAY_SHARED_TO_PRIV, self.protect.pma_from_sma)
                        } else { // sma to sma (should not hit this case)
                            unimplemented!("unknown SMA access domain in DelayStore");
                        }
                    } else if is_nta_exec {
                        if is_priv_mem(addr) { // nta to priv
                            (1, self.protect.pma_from_nta)
                        } else { // nta to shared
                            (WORD_DELAY_PRIV_TO_SHARED, MemoryProtect::Off)
                        }
                    } else { // private exec (probably)
                        if is_shared_mem(addr) { // priv to shared
                            (WORD_DELAY_PRIV_TO_SHARED, MemoryProtect::Off)
                        } else { // priv to nta
                            (1, MemoryProtect::Off)
                        }
                    };
                    self.sleep_for = delay;
                    if 0 == stage & 0x80 { // Init pre-load delay (if any)
                        break 'op Err(DeferredOp::DelayStore(stage | 0x80))
                    }
                    let mem_val =
                    if 0 != stage & 1 { stage &= !1; self.rval.x } else
                    if 0 != stage & 2 { stage &= !2; self.rval.y } else
                    if 0 != stage & 4 { stage &= !4; self.rval.z } else
                    if 0 != stage & 8 { stage &= !8; self.rval.w }
                    else { break 'op Ok(None) };
                    match access {
                        MemoryProtect::Off => self.write_mem(ctx, addr, mem_val),
                        MemoryProtect::ReadOnly | MemoryProtect::ReadZero => {}
                        MemoryProtect::AccessException => {
                            self.ins_ptr.x = self.current_ins_addr;
                            return self.exception(VMError::TempestH)
                        }
                    }
                    Err(DeferredOp::DelayStore(stage))
                }
                DeferredOp::WriteBack(index) => Ok(Some(index)),
                DeferredOp::WriteBack2(index_l, index_r) => {
                    let lval = self.lval.clone();
                    if let Some(wreg) = self.reg_index_mut(index_l) {
                        *wreg = lval;
                    }
                    Ok(Some(index_r))
                }
            } {
                Err(defer) => {
                    self.defer = Some(defer);
                }
                Ok(Some(index)) => {
                    // write back any result
                    let rval = self.rval.clone();
                    if let Some(wreg) = self.reg_index_mut(index) {
                        *wreg = rval;
                    }
                }
                Ok(None) => {}
            }
            return Ok(())
        }
        macro_rules! operation16 {
            ($l:pat_param, $r:ident => $b:expr) => {
                VMRegister{
                x: { let ($l, $r) = (self.lval.x, self.rval.x); ($b) as u16},
                y: { let ($l, $r) = (self.lval.y, self.rval.y); ($b) as u16},
                z: { let ($l, $r) = (self.lval.z, self.rval.z); ($b) as u16},
                w: { let ($l, $r) = (self.lval.w, self.rval.w); ($b) as u16},
                }
            };
        }
        macro_rules! operation8 {
            ($l:pat_param, $r:ident => $b:expr) => {
                VMRegister{
                x: ({ let ($l, $r) = (self.lval.index8(0), self.rval.index8(0)); ($b) as u8 } as u16)
                | (({ let ($l, $r) = (self.lval.index8(1), self.rval.index8(1)); ($b) as u8 } as u16) << 8),
                y: ({ let ($l, $r) = (self.lval.index8(2), self.rval.index8(2)); ($b) as u8 } as u16)
                | (({ let ($l, $r) = (self.lval.index8(3), self.rval.index8(3)); ($b) as u8 } as u16) << 8),
                z: ({ let ($l, $r) = (self.lval.index8(4), self.rval.index8(4)); ($b) as u8 } as u16)
                | (({ let ($l, $r) = (self.lval.index8(5), self.rval.index8(5)); ($b) as u8 } as u16) << 8),
                w: ({ let ($l, $r) = (self.lval.index8(6), self.rval.index8(6)); ($b) as u8 } as u16)
                | (({ let ($l, $r) = (self.lval.index8(7), self.rval.index8(7)); ($b) as u8 } as u16) << 8),
                }
            }
        }
        let addr = self.ins_ptr.x;
        let is_priv_exec = is_priv_mem(addr);
        let is_nta_exec = is_nta_mem(addr);
        let is_shm_exec = is_shared_mem(addr);
        if (self.protect.in_shared && is_shm_exec)
            || (self.protect.in_pma && is_priv_exec)
            || (self.protect.in_nta && is_nta_exec) {
            return self.exception(VMError::Explosion);
        }
        let value = self.read_mem(ctx, addr);
        self.current_ins_addr = addr;
        self.ins_ptr.inc_addr();
        let opc = Opcode::parse(value);
        #[cfg(test)]
        eprintln!("EXEC: {:04x} {:?}", addr, opc);
        let src = ((value >> 8) & 0b1111) as u8;
        let dst = ((value >> 12) & 0b1111) as u8;
        let opt = ((value >> 4) & 0b1111) as u8;
        self.lval = self.reg_index(src.into()).clone();
        self.rval = self.reg_index(dst.into()).clone();
        if let Some(wval) = match opc {
            Opcode::Nop => None,
            Opcode::Invalid => {
                self.ins_ptr.x = addr;
                return if self.protect.exec_halt_inval {
                    self.exception(VMError::Zap)
                } else { Err(VMError::Zap) }
            }
            Opcode::Halt => {
                self.ins_ptr.x = addr;
                return if self.protect.exec_halt_inval {
                    self.exception(VMError::CatchFire)
                } else { Err(VMError::CatchFire) }
            }
            Opcode::Sleep(_) => {
                if self.protect.exec_sleep {
                    self.ins_ptr.x = addr;
                    return self.exception(VMError::IceOver)
                }
                self.sleep_for = match dst & 3 {
                    0 => src as u32,
                    1 => self.lval.x as u32 & 0xff,
                    2 => self.lval.x as u32 >> 8,
                    3 => self.lval.x as u32,
                    _ => src as u32,
                };
                None
            }
            Opcode::WMove(_, _, sel) => {
                self.rval.x = match sel {
                    Swizzle::X => self.lval.x,
                    Swizzle::Y => self.lval.y,
                    Swizzle::Z => self.lval.z,
                    Swizzle::W => self.lval.w,
                };
                Some(self.rval)
            }
            Opcode::WSwap(src, _, sel) => {
                let mut lval = self.lval;
                match sel {
                    Swizzle::X => std::mem::swap(&mut self.rval.x, &mut lval.x),
                    Swizzle::Y => std::mem::swap(&mut self.rval.x, &mut lval.y),
                    Swizzle::Z => std::mem::swap(&mut self.rval.x, &mut lval.z),
                    Swizzle::W => std::mem::swap(&mut self.rval.x, &mut lval.w),
                };
                self.reg_index_mut(src).map(|l| *l = lval );
                Some(self.rval)
            }
            Opcode::WAdd(_, _, sel) => {
                self.rval.x = self.rval.x.wrapping_add(match sel {
                    Swizzle::X => self.lval.x,
                    Swizzle::Y => self.lval.y,
                    Swizzle::Z => self.lval.z,
                    Swizzle::W => self.lval.w,
                });
                Some(self.rval)
            }
            Opcode::WSub(_, _, sel) => {
                self.rval.x = self.rval.x.wrapping_sub(match sel {
                    Swizzle::X => self.lval.x,
                    Swizzle::Y => self.lval.y,
                    Swizzle::Z => self.lval.z,
                    Swizzle::W => self.lval.w,
                });
                Some(self.rval)
            }
            Opcode::Extra2 => {
                self.ins_ptr.x = addr;
                return if self.protect.exec_halt_inval {
                    self.exception(VMError::TempestH)
                } else { Err(VMError::TempestH) }
            }
            Opcode::Extra3 => {
                self.ins_ptr.x = addr;
                return if self.protect.exec_halt_inval {
                    self.exception(VMError::Zap)
                } else { Err(VMError::Zap) }
            }
            Opcode::HAdd(_, _) => {
                let v = self.lval.x
                    .saturating_add(self.lval.y)
                    .saturating_add(self.lval.z)
                    .saturating_add(self.lval.w);
                Some(VMRegister{ x: v, y: v, z: v, w: v })
            }
            Opcode::MultSat(_, _) => Some(VMRegister{
                x: self.lval.x.saturating_mul(self.rval.x),
                y: self.lval.y.saturating_mul(self.rval.y),
                z: self.lval.z.saturating_mul(self.rval.z),
                w: self.lval.w.saturating_mul(self.rval.w),
            }),
            Opcode::MultLow(_, _) => Some(VMRegister{
                x: self.lval.x.wrapping_mul(self.rval.x),
                y: self.lval.y.wrapping_mul(self.rval.y),
                z: self.lval.z.wrapping_mul(self.rval.z),
                w: self.lval.w.wrapping_mul(self.rval.w),
            }),
            Opcode::MultHi(_, _) => Some(VMRegister{
                x: ((self.lval.x as u32).saturating_mul(self.rval.x as u32) >> 16) as u16,
                y: ((self.lval.y as u32).saturating_mul(self.rval.y as u32) >> 16) as u16,
                z: ((self.lval.z as u32).saturating_mul(self.rval.z as u32) >> 16) as u16,
                w: ((self.lval.w as u32).saturating_mul(self.rval.w as u32) >> 16) as u16,
            }),
            Opcode::Divide(_, _) => {
                let quo = VMRegister{
                    x: (self.lval.x).checked_div(self.rval.x).unwrap_or(0xffff),
                    y: (self.lval.y).checked_div(self.rval.y).unwrap_or(0xffff),
                    z: (self.lval.z).checked_div(self.rval.z).unwrap_or(0xffff),
                    w: (self.lval.w).checked_div(self.rval.w).unwrap_or(0xffff),
                };
                let remain = VMRegister{
                    x: (self.lval.x).checked_rem(self.rval.x).unwrap_or(self.lval.x),
                    y: (self.lval.y).checked_rem(self.rval.y).unwrap_or(self.lval.y),
                    z: (self.lval.z).checked_rem(self.rval.z).unwrap_or(self.lval.z),
                    w: (self.lval.w).checked_rem(self.rval.w).unwrap_or(self.lval.w),
                };
                self.rval = quo;
                self.lval = remain;
                self.sleep_for = 18;
                self.defer = Some(DeferredOp::WriteBack2(src.into(), dst.into()));
                None
            }
            Opcode::RecpDivide(_, _) => {
                let quo = VMRegister{
                    x: (0x10000u32).checked_div(self.lval.x as u32).unwrap_or(0xffff) as u16,
                    y: (0x10000u32).checked_div(self.lval.y as u32).unwrap_or(0xffff) as u16,
                    z: (0x10000u32).checked_div(self.lval.z as u32).unwrap_or(0xffff) as u16,
                    w: (0x10000u32).checked_div(self.lval.w as u32).unwrap_or(0xffff) as u16,
                };
                self.rval = quo;
                self.sleep_for = 18;
                self.defer = Some(DeferredOp::WriteBack(dst.into()));
                None
            }
            Opcode::Extra14 => {
                self.ins_ptr.x = addr;
                return if self.protect.exec_halt_inval {
                    self.exception(VMError::IceOver)
                } else { Err(VMError::IceOver) }
            }
            Opcode::Extra15 => {
                self.ins_ptr.x = addr;
                return if self.protect.exec_halt_inval {
                    self.exception(VMError::RockStone)
                } else { Err(VMError::RockStone) }
            }
            Opcode::Move(..) => {
                if opt & 1 == 0 { self.rval.x = self.lval.x }
                if opt & 2 == 0 { self.rval.y = self.lval.y }
                if opt & 4 == 0 { self.rval.z = self.lval.z }
                if opt & 8 == 0 { self.rval.w = self.lval.w }
                Some(self.rval)
            }
            Opcode::Swizzle(..) => Some(VMRegister{
                x: self.rval.index(opt),
                y: self.rval.index(opt >> 2),
                z: self.rval.index(src),
                w: self.rval.index(src >> 2)
            }),
            Opcode::Load(src_reg, _, scale) |
            Opcode::LoadInc(src_reg, _, scale) |
            Opcode::Gather(src_reg, _, scale) |
            Opcode::GatherInc(src_reg, _, scale) |
            Opcode::Store(src_reg, _, scale) |
            Opcode::StoreInc(src_reg, _, scale) |
            Opcode::Scatter(src_reg, _, scale) |
            Opcode::ScatterInc(src_reg, _, scale) => {
                let mut lval = self.lval;
                let mut is_align = false;
                match opc {
                    Opcode::Load(..) | Opcode::LoadInc(..) |
                    Opcode::Store(..) | Opcode::StoreInc(..) => {
                        is_align = (self.lval.x & 0x3) == 0;
                        if scale > 0 { self.lval.y = lval.inc_addr() }
                        if scale > 1 { self.lval.z = lval.inc_addr() }
                        if scale > 2 { self.lval.w = lval.inc_addr() }
                        lval.inc_addr();
                    }
                    Opcode::GatherInc(..) |
                    Opcode::ScatterInc(..) => {
                        lval.x = inc_addr(lval.x);
                        if scale > 0 { lval.y = inc_addr(lval.y) }
                        if scale > 1 { lval.z = inc_addr(lval.z) }
                        if scale > 2 { lval.w = inc_addr(lval.w) }
                    }
                    Opcode::Gather(..) |
                    Opcode::Scatter(..) => {}
                    _ => unreachable!("did you add load/store opcodes?")
                }
                let defer_op = match opc {
                    Opcode::Load(_, dst_reg, _) |
                    Opcode::LoadInc(_, dst_reg, _) |
                    Opcode::Gather(_, dst_reg, _) |
                    Opcode::GatherInc(_, dst_reg, _) => {
                        #[cfg(test)]
                        eprintln!("priv:pc:{},s:{} {:?} {} {}", is_priv_exec, is_priv_mem(self.lval.x), opc, self.lval, self.rval);
                        DeferredOp::DelayLoad(
                            if is_align {0x40} else {0}
                            | (0x2u8 << scale).wrapping_sub(1), dst_reg)
                    }
                    Opcode::Store(..) |
                    Opcode::StoreInc(..) |
                    Opcode::Scatter(..) |
                    Opcode::ScatterInc(..) => {
                        DeferredOp::DelayStore(
                            if is_align {0x40} else {0}
                            | (0x2u8 << scale).wrapping_sub(1) as u8)
                    }
                    _ => unreachable!("did you add load/store opcodes?")
                };
                self.defer = Some(defer_op);
                match (opc, self.reg_index_mut(src_reg)) {
                    (Opcode::LoadInc(..), Some(wreg)) |
                    (Opcode::GatherInc(..), Some(wreg)) |
                    (Opcode::StoreInc(..), Some(wreg)) |
                    (Opcode::ScatterInc(..), Some(wreg)) => {
                        *wreg = lval;
                    }
                    _ => {}
                }
                None
            }
            Opcode::IncA1x1(..) => {
                if let Some(s_val) = self.reg_index_mut(src.into()) {
                    s_val.inc_addr();
                }
                None
            }
            Opcode::IncA1x2(..) => {
                if let Some(s_val) = self.reg_index_mut(src.into()) {
                    s_val.inc_addr();
                    s_val.inc_addr();
                }
                None
            }
            Opcode::IncA1x3(..) => {
                if let Some(s_val) = self.reg_index_mut(src.into()) {
                    s_val.inc_addr();
                    s_val.inc_addr();
                    s_val.inc_addr();
                }
                None
            }
            Opcode::IncA1x4(..) => {
                if let Some(s_val) = self.reg_index_mut(src.into()) {
                    s_val.inc_addr();
                    s_val.inc_addr();
                    s_val.inc_addr();
                    s_val.inc_addr();
                }
                None
            }
            Opcode::IncA2x1(..) => {
                if let Some(s_val) = self.reg_index_mut(src.into()) {
                    s_val.x = inc_addr(s_val.x);
                    s_val.y = inc_addr(s_val.y);
                }
                None
            }
            Opcode::IncA3x1(..) => {
                if let Some(s_val) = self.reg_index_mut(src.into()) {
                    s_val.x = inc_addr(s_val.x);
                    s_val.y = inc_addr(s_val.y);
                    s_val.z = inc_addr(s_val.z);
                }
                None
            }
            Opcode::IncA4x1(..) => {
                if let Some(s_val) = self.reg_index_mut(src.into()) {
                    s_val.x = inc_addr(s_val.x);
                    s_val.y = inc_addr(s_val.y);
                    s_val.z = inc_addr(s_val.z);
                    s_val.w = inc_addr(s_val.w);
                }
                None
            }
            Opcode::Skip1 => {
                self.ins_ptr.inc_addr();
                None
            }
            Opcode::Skip2 => {
                self.ins_ptr.inc_addr();
                self.ins_ptr.inc_addr();
                None
            }
            Opcode::Skip3 => {
                self.ins_ptr.inc_addr();
                self.ins_ptr.inc_addr();
                self.ins_ptr.inc_addr();
                None
            }
            Opcode::Skip4 => {
                #[cfg(test)]
                eprintln!("Skip4 {}", self.ins_ptr);
                self.ins_ptr.inc_addr();
                self.ins_ptr.inc_addr();
                self.ins_ptr.inc_addr();
                self.ins_ptr.inc_addr();
                #[cfg(test)]
                eprintln!("Skip4 {}", self.ins_ptr);
                None
            }
            Opcode::Add8          (..) => Some( operation8!(lval, rval => lval.wrapping_add(rval)) ),
            Opcode::Sub8          (..) => Some( operation8!(lval, rval => lval.wrapping_sub(rval)) ),
            Opcode::RSub8         (..) => Some( operation8!(lval, rval => rval.wrapping_sub(lval)) ),
            Opcode::Eq8           (..) => Some( operation8!(lval, rval => if lval == rval {0xff} else {0})),
            Opcode::NotEq8        (..) => Some( operation8!(lval, rval => if lval != rval {0xff} else {0})),
            Opcode::Carry8        (..) => Some( operation8!(lval, rval => lval.checked_add(rval).map_or(0xff, |_| 0)) ),
            Opcode::LessU8        (..) => Some( operation8!(lval, rval => lval.checked_sub(rval).map_or(0xff, |_| 0)) ),
            Opcode::LessEqU8      (..) => Some( operation8!(lval, rval => rval.checked_sub(lval).map_or(0, |_| 0xff))),
            Opcode::GreaterU8     (..) => Some( operation8!(lval, rval => rval.checked_sub(lval).map_or(0xff, |_| 0)) ),
            Opcode::GreaterEqU8   (..) => Some( operation8!(lval, rval => lval.checked_sub(rval).map_or(0, |_| 0xff)) ),
            Opcode::AddOver8      (..) => Some( operation8!(lval, rval => (lval as i8).checked_add(rval as i8).map_or(0xff, |_| 0)) ),
            Opcode::SubOver8      (..) => Some( operation8!(lval, rval => (lval as i8).checked_sub(rval as i8).map_or(0xff, |_| 0)) ),
            Opcode::RSubOver8     (..) => Some( operation8!(lval, rval => (rval as i8).checked_sub(lval as i8).map_or(0xff, |_| 0)) ),
            Opcode::AddSat8       (..) => Some( operation8!(lval, rval => (lval as i8).saturating_add(rval as i8)) ),
            Opcode::SubSat8       (..) => Some( operation8!(lval, rval => (lval as i8).saturating_sub(rval as i8)) ),
            Opcode::RSubSat8      (..) => Some( operation8!(lval, rval => (rval as i8).saturating_sub(lval as i8)) ),

            Opcode::Add16         (..) => Some(operation16!(lval, rval => lval.wrapping_add(rval))),
            Opcode::Sub16         (..) => Some(operation16!(lval, rval => lval.wrapping_sub(rval))),
            Opcode::RSub16        (..) => Some(operation16!(lval, rval => rval.wrapping_sub(lval))),
            Opcode::Eq16          (..) => Some(operation16!(lval, rval => if lval == rval {0xffff} else {0})),
            Opcode::NotEq16       (..) => Some(operation16!(lval, rval => if lval != rval {0xffff} else {0})),
            Opcode::Carry16       (..) => Some(operation16!(lval, rval => lval.checked_add(rval).map_or(0xffff, |_| 0))),
            Opcode::LessU16       (..) => Some(operation16!(lval, rval => lval.checked_sub(rval).map_or(0xffff, |_| 0))),
            Opcode::LessEqU16     (..) => Some(operation16!(lval, rval => rval.checked_sub(lval).map_or(0, |_| 0xffff))),
            Opcode::GreaterU16    (..) => Some(operation16!(lval, rval => rval.checked_sub(lval).map_or(0xffff, |_| 0))),
            Opcode::GreaterEqU16  (..) => Some(operation16!(lval, rval => lval.checked_sub(rval).map_or(0, |_| 0xffff))),
            Opcode::AddOver16     (..) => Some(operation16!(lval, rval => (lval as i16).checked_add(rval as i16).map_or(0xffff, |_| 0)) ),
            Opcode::SubOver16     (..) => Some(operation16!(lval, rval => (lval as i16).checked_sub(rval as i16).map_or(0xffff, |_| 0)) ),
            Opcode::RSubOver16    (..) => Some(operation16!(lval, rval => (rval as i16).checked_sub(lval as i16).map_or(0xffff, |_| 0)) ),
            Opcode::AddSat16      (..) => Some(operation16!(lval, rval => (lval as i16).saturating_add(rval as i16))),
            Opcode::SubSat16      (..) => Some(operation16!(lval, rval => (lval as i16).saturating_sub(rval as i16))),
            Opcode::RSubSat16     (..) => Some(operation16!(lval, rval => (rval as i16).saturating_sub(lval as i16))),
            Opcode::SetAll        (..) => {
                #[cfg(test)]
                eprintln!("{} SetAll {}", self.ins_ptr, self.rval);
                Some(VMRegister{ x: 0xffff, y: 0xffff, z: 0xffff, w: 0xffff })
            }
            Opcode::SetOne        (..) => {
                #[cfg(test)]
                eprintln!("{} SetOne {}", self.ins_ptr, self.rval);
                Some(VMRegister{ x: 1, y: 1, z: 1, w: 1})
            }
            Opcode::Swap          (..) => {
                let rval = self.rval;
                self.reg_index_mut(src.into()).map(|r| *r = rval );
                Some(self.lval)
            },
            Opcode::NotSrc        (..) => Some(VMRegister{ x: !self.lval.x, y: !self.lval.y, z: !self.lval.z, w: !self.lval.w, }),
            Opcode::NotDest       (..) => Some(VMRegister{ x: !self.rval.x, y: !self.rval.y, z: !self.rval.z, w: !self.rval.w, }),
            Opcode::Xor           (..) => Some(operation16!(lval, rval =>   lval ^ rval)),
            Opcode::Xnor          (..) => Some(operation16!(lval, rval =>  !lval ^ rval)),
            Opcode::Or            (..) => Some(operation16!(lval, rval =>   lval | rval)),
            Opcode::Nor           (..) => Some(operation16!(lval, rval => !(lval | rval))),
            Opcode::And           (..) => Some(operation16!(lval, rval =>   lval & rval)),
            Opcode::Nand          (..) => Some(operation16!(lval, rval => !(lval & rval))),
            Opcode::AndNot        (..) => Some(operation16!(lval, rval =>   lval & !rval)),
            Opcode::AndNotS       (..) => Some(operation16!(lval, rval =>  !lval & rval)),
            Opcode::OrNot         (..) => Some(operation16!(lval, rval =>   lval | !rval)),
            Opcode::OrNotS        (..) => Some(operation16!(lval, rval =>  !lval | rval)),
            Opcode::LShift8               (_, _) => Some( operation8!(lval, rval => rval << (lval & 7))),
            Opcode::RLogiShift8           (_, _) => Some( operation8!(lval, rval => rval >> (lval & 7))),
            Opcode::RArithShift8          (_, _) => Some( operation8!(lval, rval => (rval as i8) >> (lval & 7))),
            Opcode::LRotate8              (_, _) => Some( operation8!(lval, rval => rval.rotate_left(lval as u32 & 7))),
            Opcode::LIShift8              (_, _) => Some( operation8!(lval, rval => rval << (8u8.wrapping_sub(lval) & 7))),
            Opcode::RILogiShift8          (_, _) => Some( operation8!(lval, rval => rval >> (8u8.wrapping_sub(lval) & 7))),
            Opcode::RIArithShift8         (_, _) => Some( operation8!(lval, rval => (rval as i8) >> (8u8.wrapping_sub(lval) & 7))),
            Opcode::RRotate8              (_, _) => Some( operation8!(lval, rval => rval.rotate_right(lval as u32 & 7))),
            Opcode::LShiftLit8      (src_val, _) => Some( operation8!(   _, rval => rval.wrapping_shl(src_val as u32))),
            Opcode::RLogiShiftLit8  (src_val, _) => Some( operation8!(   _, rval => rval.wrapping_shr(src_val as u32))),
            Opcode::RArithShiftLit8 (src_val, _) => Some( operation8!(   _, rval => (rval as i8).wrapping_shr(src_val as u32))),
            Opcode::RotateLit8      (src_val, _) => Some( operation8!(   _, rval => rval.rotate_left(src_val as u32))),
            Opcode::LShift16              (_, _) => Some(operation16!(lval, rval => rval << (lval & 15))),
            Opcode::RLogiShift16          (_, _) => Some(operation16!(lval, rval => rval >> (lval & 15))),
            Opcode::RArithShift16         (_, _) => Some(operation16!(lval, rval => (rval as i16) >> (lval & 15))),
            Opcode::LRotate16             (_, _) => Some(operation16!(lval, rval => rval.rotate_left(lval as u32 & 15))),
            Opcode::LIShift16             (_, _) => Some(operation16!(lval, rval => rval << (16u16.wrapping_sub(lval) & 15))),
            Opcode::RILogiShift16         (_, _) => Some(operation16!(lval, rval => rval >> (16u16.wrapping_sub(lval) & 15))),
            Opcode::RIArithShift16        (_, _) => Some(operation16!(lval, rval => (rval as i16) >> (16u16.wrapping_sub(lval) & 15))),
            Opcode::RRotate16             (_, _) => Some(operation16!(lval, rval => rval.rotate_left(16u16.wrapping_sub(lval) as u32 & 15))),
            Opcode::LShiftLit16     (src_val, _) => Some(operation16!(   _, rval => rval.wrapping_shl(src_val as u32))),
            Opcode::RLogiShiftLit16 (src_val, _) => Some(operation16!(   _, rval => rval.wrapping_shr(src_val as u32))),
            Opcode::RArithShiftLit16(src_val, _) => Some(operation16!(   _, rval => (rval as i16).wrapping_shr(src_val as u32))),
            Opcode::RotateLit16     (src_val, _) => Some(operation16!(   _, rval => rval.rotate_right(src_val as u32))),
        } {
            if let Some(wreg) = self.reg_index_mut(dst.into()) {
                *wreg = wval;
            }
        }
        Ok(())
    }
}

pub type MemoryType = [(u16, u16); MEM_SHARED_SIZE_U];
pub type VMProcType = Box<WaveProc>;

#[derive(PartialEq)]
pub struct MemoryBlock {
    pub mem: [u16; MEM_BLOCK_WORDS],
}

impl Default for MemoryBlock {
    fn default() -> Self {
        Self { mem: [0; MEM_BLOCK_WORDS] }
    }
}

impl core::fmt::Debug for MemoryBlock {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("MemoryBlock{..}")
    }
}

impl<'de> Deserialize<'de> for MemoryBlock {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where D: de::Deserializer<'de> {
        struct VisitInner;
        impl<'de> de::Visitor<'de> for VisitInner {
            type Value = MemoryBlock;
            fn expecting(&self, formatter: &mut std::fmt::Formatter) -> std::fmt::Result {
                write!(formatter, "struct MemoryBlock")
            }
            fn visit_map<A>(self, mut map: A) -> Result<Self::Value, A::Error>
                where A: de::MapAccess<'de>, {
                let mut mem = [0; MEM_BLOCK_WORDS];
                while let Some(key) = map.next_key::<String>()? {
                    match key.as_ref() {
                        "mem" => {
                            let memory_val: PersistValue = map.next_value()?;
                            let memory_val: &[u8] = match &memory_val {
                                PersistValue::Bytes(v) => v.as_slice(),
                                _ => unimplemented!()
                            };
                            for (index, &b) in memory_val.iter().enumerate() {
                                mem[index / 2] |= if (index & 1) != 0 { (b as u16) << 8 } else { b as u16 };
                            }
                        }
                        _ => { let serde::de::IgnoredAny = map.next_value()?; }
                    }
                }
                Ok(MemoryBlock { mem, })
            }
        }
        deserializer.deserialize_struct("MemoryBlock", &["mem"], VisitInner)
    }
}

impl Serialize for MemoryBlock {
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where S: Serializer {
        let mut out =
            serializer.serialize_struct("MemoryBlock", 1)?;
        let memory_block: &[u8] = unsafe { core::mem::transmute(self.mem.as_slice()) };
        struct MemInner<'a>(&'a[u8]);
        impl Serialize for MemInner<'_> {
            fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
            where S: Serializer { serializer.serialize_bytes(&self.0) }
        }
        out.serialize_field("mem", &MemInner(memory_block))?;
        out.end()
    }
}

#[derive(Debug, Serialize, Deserialize)]
pub struct Roid {
    pub scale: u8,
    pub material: u8,
    #[serde(skip)]
    health: u32,
}

impl Default for Roid {
    fn default() -> Self {
        Self {
            scale: 15,
            material: 0,
            health: 100,
        }
    }
}

#[derive(Debug)]
pub enum EntityKind {
    Ship(Ship),
    Roid(Roid),
}
impl<'a> TryFrom<&'a EntityKind> for &'a Ship {
    type Error = ();

    fn try_from(value: &'a EntityKind) -> Result<Self, Self::Error> {
        match value {
            EntityKind::Ship(ship) => Ok(ship),
            _ => Err(())
        }
    }
}

impl Serialize for EntityKind {
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where S: Serializer {
        let name = "EntityKind";
        match self {
            EntityKind::Ship(_) => serializer.serialize_unit_variant(
                name, 0, "Ship"),
            EntityKind::Roid(value) => serializer.serialize_newtype_variant(
                name, 1, "Roid", value)
        }
    }
}

impl EntityKind {
    pub fn load_from_persist(value: PersistValue) -> Option<Self> {
        let PersistValue::Sequence(seq) = value else {
            return None
        };
        assert!(!seq.is_empty());
        let mut seq = seq.into_iter();
        let ident = seq.next()
            .expect("variant identifier");
        let ident = ident.as_str()
            .expect("variant identifier must be a string");
        Some(match ident {
            "Ship" => {
                match seq.next() {
                    Some(PersistValue::None) => {}
                    None => {}
                    _ => unimplemented!("Ship variant")
                }
                EntityKind::Ship(Ship::default())
            }
            "Roid" => {
                let roid = match seq.next() {
                    None | Some(PersistValue::None) => {
                        Roid::default()
                    }
                    Some(value @ PersistValue::Map(_)) => {
                        value.deserialize_into().expect("or else!")
                    }
                    _ => unimplemented!("Roid variant")
                };
                EntityKind::Roid(roid)
            }
            _ => {
                unimplemented!("unknown EntityKind {ident}");
            }
        })
    }
}

#[derive(Debug, PartialEq)]
pub struct PhysicsEntity {
    pub pos: Point2,
    pub vel: Point2,
    pub accel: Point2,
    pub heading: f32,
    pub head_vec: Point2,
    pub spin: f32,
}
impl Default for PhysicsEntity {
    fn default() -> Self {
        Self {
            pos: Point2::default(),
            vel: Point2::default(),
            accel: Point2::default(),
            heading: 0.0,
            head_vec: Point2 { x: 0.0, y: -1.0 },
            spin: 0.0,
        }
    }
}

impl PhysicsEntity {
    pub fn randomize_position(&mut self) {
        let mut rng = rand::thread_rng();
        let (dir_s, dir_c) = rng.gen_range(0.0..f32::consts::TAU).sin_cos();
        let speed: f32 = rng.gen_range(10.0..100.0);
        self.pos = Point2::new(
            rng.gen_range(0.0..RIGHT_EDGE),
            rng.gen_range(0.0..BOTTOM_EDGE));
        self.vel = Point2::new(dir_c, dir_s) * speed;
        self.accel = Point2::default();
        self.spin = rng.gen_range(-5.0..5.0);
        self.heading = rng.gen_range(0.0..1.0);
    }

    pub fn load_from_persist(value: PersistValue) -> Option<(Self, Option<u32>)> {
        let PersistValue::Map(mapping) = value else {
            return None
        };
        let mut eid: Option<u32> = None;
        let mut x: Option<f32> = None;
        let mut y: Option<f32> = None;
        let mut vx: Option<f32> = None;
        let mut vy: Option<f32> = None;
        let mut heading: Option<f32> = None;
        let mut spin: Option<f32> = None;
        for (key, value) in mapping {
            match key.as_str()? {
                "V" => {
                    assert_eq!(value.as_u32().unwrap(), 7);
                }
                "eid" => { eid = Some(value.as_u32()?); }
                "x" => { x = Some(value.as_f32()?); }
                "y" => { y = Some(value.as_f32()?); }
                "vx" => { vx = Some(value.as_f32()?); }
                "vy" => { vy = Some(value.as_f32()?); }
                "hdg" => { heading = Some(value.as_f32()?); }
                "h" => { heading = Some(value.as_f32()?); }
                "s" => { spin = Some(value.as_f32()?); }
                _ => {
                    unimplemented!("PhysicsEntity key: {key:?}")
                }
            }
        }
        let heading = heading.unwrap_or_default();
        let (head_s, head_c) = (heading * f32::consts::TAU).sin_cos();
        Some((PhysicsEntity {
            pos: Point2::new(x.unwrap_or_default(), y.unwrap_or_default()),
            vel: Point2::new(vx.unwrap_or_default(), vy.unwrap_or_default()),
            accel: Point2::default(),
            heading, head_vec: Point2::new(head_s, -head_c),
            spin: spin.unwrap_or_default(),
        }, eid))
    }
}

impl Serialize for PhysicsEntity {
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where S: Serializer {
        let count = 7;
        let mut out =
            serializer.serialize_struct("PhysicsEntity", count)?;
        out.serialize_field("V", &7u32)?;
        out.serialize_field("x", &self.pos.x)?;
        out.serialize_field("y", &self.pos.y)?;
        out.serialize_field("vx", &self.vel.x)?;
        out.serialize_field("vy", &self.vel.y)?;
        if count == 7 {
            out.serialize_field("h", &self.heading)?;
        } else {
            out.serialize_field("hdg", &self.heading)?;
        }
        out.serialize_field("s", &self.spin)?;
        out.end()
    }
}

#[derive(Debug, Clone, PartialEq)]
pub struct NavEntry {
    dist: f32,
    eid: u32,
    pos: Point2,
    sine_norm: f32,
    cosine_norm: f32,
    r_cosine_norm: f32,
}

#[derive(Debug)]
pub struct Ship {
    pub near: Vec<NavEntry>,
    pub narrow: Option<NavEntry>,
    pub ray: Option<NavEntry>,
    pub ident: bool,
    pub color: u16,
}

impl Default for Ship {
    fn default() -> Self {
        Self {
            near: Vec::with_capacity(8),
            narrow: None,
            ray: None,
            ident: false,
            color: 0xffff,
        }
    }
}

impl Display for PhysicsEntity {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "Physics([{}, {}], [{}, {}] {:4x})",
            self.pos.x, self.pos.y, self.vel.x, self.vel.y,
            (self.heading * 32768.0) as u16
            )
    }
}
impl Ship {
    pub fn load_from_persist(value: PersistValue) -> Option<(Ship, Option<u32>, Option<PhysicsEntity>, Option<(FlightModule, NavModule, RadModule)>)> {
        let PersistValue::Map(mapping) = value else {
            return None
        };
        let mut eid: Option<u32> = None;
        let mut phy: Option<PhysicsEntity> = None;
        let mut flight: Option<FlightModule> = None;
        let mut nav: Option<NavModule> = None;
        let mut rad: Option<RadModule> = None;
        for (key, value) in mapping {
            match key.as_str()? {
                "V" => {
                    assert_eq!(value.as_u32().unwrap(), 1, "ship version");
                }
                "x" => { phy.get_or_insert_default().pos.x = value.as_f32()?; }
                "y" => { phy.get_or_insert_default().pos.y = value.as_f32()?; }
                "vx" => { phy.get_or_insert_default().vel.x = value.as_f32()?; }
                "vy" => { phy.get_or_insert_default().vel.y = value.as_f32()?; }
                "vel_x" => { phy.get_or_insert_default().vel.x = value.as_f32()?; }
                "vel_y" => { phy.get_or_insert_default().vel.y = value.as_f32()?; }
                "hdg" => { phy.get_or_insert_default().heading = value.as_f32()?; }
                "heading" => { phy.get_or_insert_default().heading = value.as_f32()?; }
                "s" => { phy.get_or_insert_default().spin = value.as_f32()?; }
                "spin" => { phy.get_or_insert_default().spin = value.as_f32()?; }
                "phy" => {
                    let (phy_entity, maybe_eid) =
                        PhysicsEntity::load_from_persist(value)
                        .expect("Ship > PhysicsEntity");
                    phy = Some(phy_entity);
                    eid = maybe_eid;
                }
                "flight" => { flight = Some(value.deserialize_into().ok()?); }
                "nav" => { nav = Some(value.deserialize_into().ok()?); }
                "rad" => { rad = Some(value.deserialize_into().ok()?); }
                _ => {
                    unimplemented!("Ship unpersist key: {key:?}")
                }
            }
        }
        Some((
            Ship {
                near: Vec::with_capacity(8),
                ..Default::default()
            },
            eid,
            phy,
            if let (Some(flight), Some(nav), Some(rad)) = (flight, nav, rad) {
                Some((flight, nav, rad))
            } else { None }
        ))
    }
}

// impl Serialize for Ship {
//     fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
//     where S: Serializer {
//         let mut out =
//             serializer.serialize_struct("Ship", 5)?;
//         // the hardcoded constant is EVIL, remember to update it!
//         out.serialize_field("V", &1)?;
//         out.serialize_field("phy", &self.phy)?;
//         out.serialize_field("flight", &self.flight)?;
//         out.serialize_field("rad", &self.rad)?;
//         out.serialize_field("nav", &self.nav)?;
//         out.end()
//     }
// }

#[derive(Debug, Default, Serialize, Deserialize, PartialEq)]
#[serde(default)]
pub struct VMThreadContext {
}

impl ModuleBank for WaveProc {
    fn read_bank(&mut self, _: &mut Cycle, offset: u8) -> u16 {
        match offset {
            0x0 => (if self.is_running {1} else {0}
                | if self.sleep_for > 0 {1<<1} else {0}),
            0x1 => self.core_id,
            0x2 => self.protect.to_u16(),
            0x3 => 0, // protection register future use maybe
            0x4 => 0, // CCRL
            0x5..0x8 => 0, // CUID
            0x8 => self.save_except.x,
            0x9 => self.save_except.y,
            0xa => self.save_except.z,
            0xb => self.save_except.w,
            0xc => self.save_ri.x,
            0xd => self.save_ri.y,
            0xe => self.save_ri.z,
            0xf => self.save_ri.w,
            0x10 => 0,
            0x11 => self.bank1_select, // thread 0 bank
            0x12 => self.bank1_select, // thread 0 bank
            0x13 => 0xf000,
            0x18 => self.core_id,
            0x19..0x20 => self.mod_selects[offset as usize - 0x19],
            _ => 0,
        }
    }

    fn write_bank(&mut self, ctx: &mut Cycle, offset: u8, value: u16) {
        let reg_enable = !self.protect.reg_saves || !self.is_running;
        match offset {
            // Thread 0
            0x0 => if (value & 1) != 0 && !self.is_running {
                self.is_running = true;
            }
            0x2 => if !self.is_running {
                self.protect = VMProtections::from(value);
            }
            0x4 => if !self.protect.core_control || !self.is_running { // Const
                self.sleep_for += 8;
                let meme = &self.con_store.mem;
                self.cval[0] = VMRegister{x:meme[ 0], y:meme[ 1], z:meme[ 2], w:meme[ 3]};
                self.cval[1] = VMRegister{x:meme[ 4], y:meme[ 5], z:meme[ 6], w:meme[ 7]};
                self.cval[2] = VMRegister{x:meme[ 8], y:meme[ 9], z:meme[10], w:meme[11]};
                self.cval[3] = VMRegister{x:meme[12], y:meme[13], z:meme[14], w:meme[15]};
                self.cval[4] = VMRegister{x:meme[16], y:meme[17], z:meme[18], w:meme[19]};
                self.cval[5] = VMRegister{x:meme[20], y:meme[21], z:meme[22], w:meme[23]};
                self.cval[6] = VMRegister{x:meme[24], y:meme[25], z:meme[26], w:meme[27]};
                self.cval[7] = VMRegister{x:meme[28], y:meme[29], z:meme[30], w:meme[31]};
            }
            0x08 => if reg_enable { self.save_except.x = value; },
            0x09 => if reg_enable { self.save_except.y = value; },
            0x0a => if reg_enable { self.save_except.z = value; },
            0x0b => if reg_enable { self.save_except.w = value; },
            0x0c => if reg_enable { self.save_ri.x = value; },
            0x0d => if reg_enable { self.save_ri.y = value; },
            0x0e => if reg_enable { self.save_ri.z = value; },
            0x0f => if reg_enable { self.save_ri.w = value; },
            0x11 | 0x12 => if reg_enable { // thread 0 bank
                unsafe {
                    let value = value as usize;
                    if value >= MEM_BLOCK_START && value < MEM_BLOCK_END {
                        let value = value - MEM_BLOCK_START;
                        let length = (*ctx.user).mem_blocks.len();
                        if value > length {
                            (*ctx.user).mem_blocks.reserve(value - length);
                        }
                    }
                }
                self.bank1_select = value;
            },
            0x19..0x20 => if reg_enable {
                self.mod_selects[offset as usize - 0x19] = value;
            }
            _ => {},
        }
    }
}

enum IOModule {
    Thread,
    Module(u16),
}

#[derive(Debug, Serialize, PartialEq)]
pub struct VMUser {
    #[serde(default)]
    pub eid: u32,
    #[serde(default = "default_thread0")]
    pub proc: VMProcType,
    #[serde(default = "default_thread1")]
    pub agent: VMProcType,
    #[serde(skip)]
    pub ship_index: Option<usize>,
    pub flight: FlightModule,
    pub nav: NavModule,
    pub rad: RadModule,
    pub user_login: String,
    pub user_name: String,
    pub user_color: u32,
    pub user_color_loaded: bool,
    #[serde(skip)]
    pub ident_time: u32,
    #[serde(skip)]
    pub requested_fields: u32,
    pub mem_blocks: Vec<MemoryBlock>,
}
fn default_thread0() -> Box<WaveProc> {
    Box::new(WaveProc::new(0))
}
fn default_thread1() -> Box<WaveProc> {
    Box::new(WaveProc::new(1))
}

impl Default for VMUser {
    fn default() -> Self {
        Self {
            eid: 0,
            proc: default_thread0(),
            agent: default_thread1(),
            ship_index: None,
            flight: FlightModule {
                color: 0xffff,
                ..Default::default()
            },
            nav: NavModule {
                ..Default::default()
            },
            rad: RadModule {
                ..Default::default()
            },
            user_color: 0xffffff,
            user_color_loaded: false,
            ident_time: 0,
            requested_fields: 0,
            user_name: String::default(),
            user_login: String::default(),
            mem_blocks: Vec::new(),
        }
    }
}

impl VMUser {
    pub fn dump(&self) {
        println!("Context: {} {:6x}", self.user_login, self.user_color);
        println!("Flight: {}", self.flight);
        println!("Nav: {}", self.nav);
    }

    pub fn load_from_persist(value: PersistValue) -> Option<(Self, Option<u32>, Option<Ship>, Option<PhysicsEntity>)> {
        let PersistValue::Map(mapping) = value
            else { return None };
        let mut eid: Option<u32> = None;
        let mut proc: Option<VMProcType> = None;
        let mut agent: Option<VMProcType> = None;
        let mut ship: Option<Ship> = None;
        let mut phy: Option<PhysicsEntity> = None;
        let mut flight: Option<FlightModule> = None;
        let mut nav: Option<NavModule> = None;
        let mut rad: Option<RadModule> = None;
        let mut user_login: Option<String> = None;
        let mut user_name: Option<String> = None;
        let mut user_color: Option<u32> = None;
        let mut user_color_loaded: Option<bool> = None;
        let mut mem_blocks: Option<Vec<MemoryBlock>> = None;
        for (key, value) in mapping {
            match key.as_str()? {
                "eid" => {
                    let u_eid = value.as_u32().unwrap();
                    match &eid { // this can get tossed after the next data migration
                        Some(0) | None => {
                            eid = Some(u_eid);
                        }
                        Some(o_eid) => {
                            if *o_eid != u_eid && u_eid != 0 {
                                panic!("something has gone very wrong")
                            }
                        }
                    }
                }
                "proc" => {
                    proc = Some(Box::new(value.deserialize_into().unwrap()));
                }
                "agent" => {
                    agent = Some(Box::new(value.deserialize_into().unwrap()));
                }
                "ship" => {
                    let (ship_data, maybe_eid, maybe_physics, maybe_modules)
                        = Ship::load_from_persist(value)?;
                    ship = Some(ship_data);
                    if eid.is_none() {
                        eid = maybe_eid;
                    }
                    phy = maybe_physics;
                    if let Some((m_flight, m_nav, m_rad)) = maybe_modules {
                        flight = Some(m_flight);
                        nav = Some(m_nav);
                        rad = Some(m_rad);
                    }
                }
                "flight" => {
                    flight = Some(value.deserialize_into().unwrap());
                }
                "nav" => {
                    nav = Some(value.deserialize_into().unwrap());
                }
                "rad" => {
                    rad = Some(value.deserialize_into().unwrap());
                }
                "user_login" => { user_login = Some(value.as_str()?.into()); }
                "user_name" => { user_name = Some(value.as_str()?.into()); }
                "user_color" => { user_color = Some(value.as_u32()?); }
                "user_color_loaded" => { user_color_loaded = Some(value.as_bool()?); }
                "mem_blocks" => {
                    let PersistValue::Sequence(the_blocks) = value else {
                        panic!("blocks are not real, but they can hurt the program");
                    };
                    let mut vec_mem_blocks: Vec<MemoryBlock> = Vec::with_capacity(the_blocks.len());
                    for block in the_blocks {
                        vec_mem_blocks.push(block.deserialize_into().unwrap());
                    }
                    mem_blocks = Some(vec_mem_blocks);
                }
                _ => unimplemented!("VMUser key {key:?}")
            }
        }
        Some((Self {
            eid: eid.clone().unwrap_or_default(),
            proc: proc.unwrap_or_else(|| Box::new(WaveProc::new(0))),
            agent: agent.unwrap_or_else(|| Box::new(WaveProc::new(1))),
            flight: flight.unwrap_or_default(),
            nav: nav.unwrap_or_default(),
            rad: rad.unwrap_or_default(),
            user_login: user_login.unwrap(),
            user_name: user_name.unwrap(),
            user_color: user_color.unwrap(),
            user_color_loaded: user_color_loaded.unwrap_or_default(),
            mem_blocks: mem_blocks.unwrap_or_default(),
            ..Default::default()
        }, eid, ship, phy
        ))
    }

    fn io_decode<'p>(&'p mut self, proc: &'p mut WaveProc, addr: u16) -> Option<(&'p mut dyn ModuleBank, u8)> {
        let (io, offset) = match addr {
            0x00..=0x1f => (IOModule::Thread, addr as u8),
            0x20..=0x3f => (IOModule::Module(proc.mod_selects[0]), (addr - 0x20) as u8),
            0x40..=0x5f => (IOModule::Module(proc.mod_selects[1]), (addr - 0x40) as u8),
            0x60..=0x7f => (IOModule::Module(proc.mod_selects[2]), (addr - 0x60) as u8),
            0x80..=0x9f => (IOModule::Module(proc.mod_selects[3]), (addr - 0x80) as u8),
            0xa0..=0xbf => (IOModule::Module(proc.mod_selects[4]), (addr - 0xa0) as u8),
            0xc0..=0xdf => (IOModule::Module(proc.mod_selects[5]), (addr - 0xc0) as u8),
            0xe0..=0xff => (IOModule::Module(proc.mod_selects[6]), (addr - 0xe0) as u8),
            _ => return None,
        };
        Some((match io {
            IOModule::Thread => proc,
            IOModule::Module(0x0001) => self.proc.as_mut(),
            IOModule::Module(0x0002) => self.agent.as_mut(),
            IOModule::Module(0x1001) => &mut self.proc.con_store,
            IOModule::Module(0x1002) => &mut self.agent.con_store,
            IOModule::Module(0x4000) => &mut self.flight,
            IOModule::Module(0x4040) => &mut self.rad,
            IOModule::Module(0x4050) => &mut self.nav,
            IOModule::Module(_) => return None,
        }, offset))
    }

    pub fn set_color(&mut self, color: u32) {
        let (r, g, b) = ((color >> 16) as u8, (color >> 8) as u8, color as u8);
        self.flight.color =
            (((r & 0b0011111000) as u16) << 8) |
            (((g & 0b0011111100) as u16) << 3) |
            (((b & 0b0011111000) as u16) >> 3);
    }
}

pub fn read_io(proc: &mut WaveProc, ctx: &mut Cycle, addr: u16) -> u16 {
    unsafe {
        if let Some((thing, offset)) = (*ctx.user).io_decode(proc, addr) {
            thing.read_bank(ctx, offset)
        } else { 0 }
    }
}

pub fn write_io(proc: &mut WaveProc, ctx: &mut Cycle, addr: u16, value: u16) {
    unsafe {
        if let Some((thing, offset)) = (*ctx.user).io_decode(proc, addr) {
            thing.write_bank(ctx, offset, value)
        }
    }
}

pub struct Hit {
    pos_normal: Point2,
    lhs_pos: Point2,
    lhs_vel: Point2,
    lhs_spin: f32,
    l_impulse: Point2,
    rhs_pos: Point2,
    rhs_vel: Point2,
    rhs_spin: f32,
    r_impulse: Point2,
}

pub struct SimulationVM {
    users: HashMap<u64, Box<VMUser>>,
    physics_entities: Vec<(u32, PhysicsEntity)>,
    display_entities: Vec<(u32, EntityKind)>,
    collision_events: VecDeque<Hit>,
    processes: VecDeque<*mut VMUser>,
    memory: MemoryType,
}

impl SimulationVM {
    pub fn load_from_persist(value: PersistValue) -> Option<Self> {
        let PersistValue::Map(mapping) = value else {
            return None
        };
        let mut users: HashMap<u64, Box<VMUser>> = HashMap::new();
        let mut physics_entities = Vec::with_capacity(VM_INIT_USER_COUNT);
        let mut display_entities = Vec::with_capacity(VM_INIT_USER_COUNT);
        let mut memory = [(0,0); MEM_SHARED_SIZE_U];
        let mut persist_version = 1u32;
        let mut has_display_entities = false;
        for (key, value) in mapping {
            match key.as_str()? {
                "V" => {
                    persist_version = value.as_u32().unwrap();
                    assert_eq!(persist_version, 2);
                }
                "memory" => {
                    let memory_val: &[u8] = value.as_bytes()?;
                    for (index, &b) in memory_val.iter().enumerate() {
                        memory[index / 2].0 |= if (index & 1) != 0 { (b as u16) << 8 } else { b as u16 };
                    }
                }
                "users" => {
                    let PersistValue::Map(users_map) = value
                        else { panic!("SimulationVM users is the wrong type") };
                    users.reserve(users_map.len());
                    for (uid, user_value) in users_map {
                        let (mut user, eid, ship, phy) =
                            VMUser::load_from_persist(user_value)?;
                        let eid = eid.unwrap_or_else(|| user.eid);
                        if let Some(phy) = phy {
                            let ship = ship.expect("physics migration data must include ship");
                            let phy_index = physics_entities.len();
                            let display_index = display_entities.len();
                            // needed until a better serialization format is used
                            assert_eq!(phy_index, display_index, "user data is inconsistently mapped");
                            user.ship_index = Some(phy_index);
                            physics_entities.push((eid, phy));
                            display_entities.push((eid, EntityKind::Ship(ship)));
                        }
                        users.insert(uid.as_u64()?, Box::new(user));
                    }
                }
                "physics_entities" => {
                    let PersistValue::Sequence(value) = value
                        else { panic!("SimulationVM::physics_entities is the wrong type") };
                    physics_entities.reserve(value.len());
                    for entity_pair in value {
                        let PersistValue::Sequence(pair) = entity_pair
                            else { panic!("SimulationVM physics_entity pair is the wrong type") };
                        if pair.len() < 2 { panic!("invalid entity data pair"); }
                        let mut pair = pair.into_iter();
                        let eid = pair.next().unwrap()
                            .as_u32().unwrap();
                        let (phy, old_eid) =
                            PhysicsEntity::load_from_persist(pair.next().unwrap())
                            .expect("physics entity");
                        assert!(old_eid.is_none());
                        physics_entities.push((eid, phy));
                    }
                }
                "display_entities" => {
                    let PersistValue::Sequence(value) = value
                        else { panic!("SimulationVM::display_entities is the wrong type") };
                    display_entities.reserve(value.len());
                    for entity_pair in value {
                        let PersistValue::Sequence(pair) = entity_pair
                            else { panic!("SimulationVM display_entity pair is the wrong type") };
                        if pair.len() < 2 { panic!("invalid entity data pair"); }
                        let mut pair = pair.into_iter();
                        let eid = pair.next().unwrap()
                            .as_u32().unwrap();
                        let kind =
                            EntityKind::load_from_persist(pair.next().unwrap())
                            .expect("entity kind");
                        display_entities.push((eid, kind));
                    }
                    has_display_entities = true;
                }
                _ => {
                    unimplemented!("SimulationVM key: {key:?}");
                }
            }
        }
        if persist_version == 2 {
            assert!(has_display_entities);
        }
        for (_, user) in users.iter_mut() {
            let eid = user.eid;
            assert!(eid > 0);
            user.ship_index =
                physics_entities.iter()
                .position(|(phy_eid, _)| *phy_eid == eid);
            let ent_index =
                display_entities.iter()
                .position(|(ent_eid, _)| *ent_eid == eid);
            assert_eq!(user.ship_index, ent_index);
        }
        for (eid, _) in display_entities.iter() {
            assert!(*eid > 0);
        }
        for (eid, _) in physics_entities.iter() {
            assert!(*eid > 0);
        }
        let mut vm = SimulationVM {
            users,
            physics_entities,
            display_entities,
            collision_events: VecDeque::with_capacity(24),
            processes: VecDeque::with_capacity(VM_INIT_PROC_COUNT),
            memory,
        };
        for user in vm.users.values_mut() {
            if user.proc.is_running || user.agent.is_running {
                let user_addr: *mut VMUser = Box::as_mut(user);
                if !vm.processes.contains(&user_addr) {
                    vm.processes.push_back(user_addr);
                }
            }
        }
        Some(vm)
    }
}

impl Serialize for SimulationVM {
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where S: Serializer {
        let mut out =
            serializer.serialize_struct("SimulationVM", 5)?;
        struct MemBlock([u8; MEM_SHARED_SIZE_U * 2]);
        let mut memory_block = [0u8; MEM_SHARED_SIZE_U * 2];
        for (index, (w, _)) in self.memory.iter().enumerate() {
            memory_block[index * 2] = *w as u8;
            memory_block[index * 2 + 1] = (*w >> 8) as u8;
        }
        impl Serialize for MemBlock {
            fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
            where S: Serializer { serializer.serialize_bytes(&self.0) }
        }
        out.serialize_field("V", &2)?;
        out.serialize_field("memory", &MemBlock(memory_block))?;
        out.serialize_field("users", &self.users)?;
        out.serialize_field("physics_entities", &self.physics_entities)?;
        out.serialize_field("display_entities", &self.display_entities)?;
        out.end()
    }
}

pub trait VMAccessPriv {
    fn read_priv(&self, core_id: u8, addr: u16) -> u16;
    fn write_priv(&mut self, core_id: u8, addr: u16, value: u16);
}
unsafe impl Send for SimulationVM {}

pub struct VMThreads<'a> {
    iter: std::collections::vec_deque::Iter<'a, *mut VMUser>
}
impl Iterator for VMThreads<'_> {
    type Item = String;

    fn next(&mut self) -> Option<Self::Item> {
        let user = unsafe { self.iter.next()?.as_ref()? };
        let val = user.read_priv(0, user.proc.ins_ptr.x);
        Some(format!("{} {:4x}: {}", user.proc, val, Opcode::parse(val)))
    }
}

impl VMAccessPriv for VMUser {
    fn read_priv(&self, core_id: u8, addr: u16) -> u16 {
        let proc =
            if core_id == 0 { self.proc.as_ref() }
            else if core_id == 1 { self.agent.as_ref() }
            else { return 0 };
        if addr < 0x40 {
            proc.reg_index((addr >> 2).into()).index(addr as u8)
        } else if addr < MEM_PRIV_NVT_END {
            proc.priv_mem[addr as usize - MEM_PRIV_NV_START_U]
        } else if addr < MEM_PRIV_NV_END {
            let bank = proc.bank1_select as usize;
            if bank >= MEM_BLOCK_START && bank < MEM_BLOCK_END {
                let bank_index = bank - MEM_BLOCK_START;
                self.mem_blocks[bank_index]
                    .mem[addr as usize - MEM_PRIV_NVT_END as usize]
            } else { 0 }
        } else { 0 }
    }
    fn write_priv(&mut self, core_id: u8, addr: u16, value: u16) {
        let proc =
            if core_id == 0 { self.proc.as_mut() }
            else if core_id == 1 { self.agent.as_mut() }
            else { return };
        if addr < 0x40 {
            let reg = proc.reg_index_priv_mut((addr >> 2).into());
            *reg.index_mut(addr as u8) = value;
        } else if addr < MEM_PRIV_NVT_END {
            proc.priv_mem[addr as usize - MEM_PRIV_NV_START_U] = value;
        } else if addr < MEM_PRIV_NV_END {
            let bank = proc.bank1_select as usize;
            if bank >= MEM_BLOCK_START && bank < MEM_BLOCK_END {
                let bank_index = bank - MEM_BLOCK_START;
                self.mem_blocks[bank_index]
                    .mem[addr as usize - MEM_PRIV_NVT_END as usize]
                    = value;
            }
        }
    }
}

impl SimulationVM {
    pub fn new() -> Box<Self> {
        Box::new(Self {
            users: HashMap::with_capacity(VM_INIT_USER_COUNT),
            physics_entities: Vec::with_capacity(VM_INIT_USER_COUNT),
            display_entities: Vec::with_capacity(VM_INIT_USER_COUNT),
            collision_events: VecDeque::with_capacity(24),
            processes: VecDeque::with_capacity(VM_INIT_PROC_COUNT),
            memory: [(0,0); MEM_SHARED_SIZE_U],
        })
    }
    pub fn find_user(&self, user: u64) -> Option<&VMUser> {
        self.users.get(&user).map(|u| u.as_ref())
    }
    pub fn find_user_mut(&mut self, user: u64) -> Option<&mut VMUser> {
        self.users.get_mut(&user).map(|u| u.as_mut())
    }
    pub fn find_user_eid(&mut self, eid: u32) -> Option<&mut Box<VMUser>> {
        self.users.values_mut().find(|user| user.eid == eid)
    }
    pub fn find_phy_eid(&mut self, eid: u32) -> Option<&mut PhysicsEntity> {
        self.physics_entities.iter_mut()
            .find(|(phy_eid, _)| *phy_eid == eid)
            .map(|(_, phy)| phy)
    }
    pub fn make_user(&mut self, user: u64) -> &mut Box<VMUser> {
        self.users.entry(user).or_insert_with(|| {
            let user = Box::new(VMUser::default());
            user
        });
        self.users.get_mut(&user).unwrap()
    }
    pub fn get_user_and_ship(&self, user: u64) -> Option<(&VMUser, &PhysicsEntity, &Ship)> {
        let user = self.users.get(&user)?;
        let ship_index = *user.ship_index.as_ref()?;
        let (_, maybe_phy) = self.physics_entities.get(ship_index)?;
        let maybe_entity = self.display_entities.get(ship_index)?;
        let ship = match maybe_entity {
            (_, EntityKind::Ship(ship)) => ship,
            (_, _) => unreachable!()
        };
        Some((user, maybe_phy, ship))
    }
    pub fn get_user_and_ship_mut(&mut self, user: u64) -> Option<(&mut VMUser, &mut PhysicsEntity, &mut Ship)> {
        let user = self.users.get_mut(&user)?;
        let ship_index = *user.ship_index.as_ref()?;
        let (_, maybe_phy) = self.physics_entities.get_mut(ship_index)?;
        let maybe_entity = self.display_entities.get_mut(ship_index)?;
        let ship = match maybe_entity {
            (_, EntityKind::Ship(ship)) => ship,
            (_, _) => unreachable!()
        };
        Some((user, maybe_phy, ship))
    }
    pub fn sys_clear_shared(&mut self) {
        for (v, _) in self.memory.iter_mut() {
            *v = 0;
        }
    }
    pub fn sys_clear_col(&mut self, mut col: usize) {
        col <<= 5;
        for (index, (v, _)) in self.memory.iter_mut().enumerate() {
            if (index & 0x00e0) == col {
                *v = 0;
            }
        }
    }
    pub fn sys_halt_all(&mut self) {
        for (_, user) in self.users.iter_mut() {
            user.proc.is_running = false;
            user.agent.is_running = false;
        }
        for (v, _) in self.memory.iter_mut() {
            *v = 0;
        }
    }
    pub fn user_run(&mut self, user: u64) {
        let user = self.make_user(user);
        let user_addr: *mut VMUser = Box::as_mut(user);
        user.proc.is_running = true;
        if !self.processes.contains(&user_addr) {
            self.processes.push_back(user_addr);
        }
    }
    pub fn user_halt(&mut self, user: u64) {
        let user = self.make_user(user);
        user.proc.is_running = false;
    }
    pub fn user_reset(&mut self, user: u64) {
        let user = self.make_user(user);
        *user.proc = WaveProc::new(0);
    }
    pub fn user_restart(&mut self, user: u64) {
        let user = self.make_user(user);
        user.proc.ins_ptr.x = 0x40;
    }
    pub fn agent_run(&mut self, user: u64) {
        let user = self.make_user(user);
        let user_addr: *mut VMUser = Box::as_mut(user);
        user.agent.is_running = true;
        if !self.processes.contains(&user_addr) {
            self.processes.push_back(user_addr);
        }
    }
    pub fn agent_halt(&mut self, user: u64) {
        let user = self.make_user(user);
        user.agent.is_running = false;
    }
    pub fn agent_reset(&mut self, user: u64) {
        let user = self.make_user(user);
        *user.agent = WaveProc::new(1);
    }
    pub fn agent_restart(&mut self, user: u64) {
        let user = self.make_user(user);
        user.agent.ins_ptr.x = 0x40;
    }
    pub fn user_new(&mut self, user: u64) -> &mut Box<VMUser> {
        self.make_user(user)
    }
    pub fn user_new_with_update(&mut self, user: u64, user_name: String, user_login: String, user_color: u32) {
        let user = self.make_user(user);
        user.user_name = user_name;
        user.user_login = user_login;
        user.user_color = user_color;
        if !user.user_color_loaded {
            user.user_color_loaded = true;
            user.set_color(user_color);
        }
    }
    pub fn user_dump(&mut self, user: u64) {
        let user = self.make_user(user);
        user.dump();
        user.proc.dump();
    }
    pub fn memory_invalidate(&mut self) {
        for m in self.memory.iter_mut() {
            m.1 = !m.0
        }
    }
    pub fn threads(&mut self) -> VMThreads<'_> {
        VMThreads{
            iter: self.processes.iter()
        }
    }
    pub fn users_apply<F>(&mut self, mut apply: F)
        where F: for<'a> FnMut(&'a mut VMUser, u64) -> (),
    {
        for (uid, user) in self.users.iter_mut() {
            apply(user.as_mut(), *uid);
        }
    }
    pub fn ships_apply<F>(&mut self, mut apply: F)
        where F: for<'a> FnMut(&'a mut Ship, &'a mut PhysicsEntity, u64) -> (),
    {
        for (uid, user) in self.users.iter_mut() {
            if let Some(ship_index) = user.ship_index {
                if let (Some((eid_ship, ship)), Some((eid_phy, phy))) = (
                    self.display_entities.get_mut(ship_index),
                    self.physics_entities.get_mut(ship_index)) {
                    assert_eq!(*eid_ship, *eid_phy);
                    match ship {
                        EntityKind::Ship(ship) => {
                            apply(ship, phy, *uid);
                        }
                        _ => unreachable!("user attached to a non-Ship!")
                    }
                }
            }
        }
    }

    pub fn read_shared(&self, addr: u16) -> u16 {
        match addr {
            MEM_SHARED_START..MEM_SHARED_END =>
                self.memory[
                    (addr as usize)
                    .wrapping_sub(MEM_SHARED_START_U)
                ].0,
            _ => 0
        }
    }

    fn instance_ship(&mut self) -> (usize, u32, &mut PhysicsEntity, &mut Ship) {
        let ship_index = self.display_entities.len();
        let phys_index = self.physics_entities.len();
        if phys_index != ship_index {
            todo!("meisaka did not make adding different object kinds happen properly")
        }
        let phy = PhysicsEntity::default();
        let eid = self.gen_eid();
        self.physics_entities.push((eid, phy));
        self.display_entities.push((eid, EntityKind::Ship(Ship::default())));
        let (_, phy) = self.physics_entities.last_mut().unwrap();
        let (_, ent) = self.display_entities.last_mut().unwrap();
        match ent {
            EntityKind::Ship(ship) => (ship_index, eid, phy, ship),
            _ => unreachable!("instance_ship is borked")
        }
    }

    pub fn instance_roid(&mut self) -> (usize, &mut PhysicsEntity, &mut Roid) {
        let entity_index = self.display_entities.len();
        let phys_index = self.physics_entities.len();
        if phys_index != entity_index {
            todo!("meisaka did not make adding different object kinds happen properly")
        }
        let phy = PhysicsEntity::default();
        let eid = self.gen_eid();
        self.physics_entities.push((eid, phy));
        self.display_entities.push((eid, EntityKind::Roid(Roid::default())));
        let (_, phy) = self.physics_entities.last_mut().unwrap();
        let (_, ent) = self.display_entities.last_mut().unwrap();
        match ent {
            EntityKind::Roid(roid) => (entity_index, phy, roid),
            _ => unreachable!("instance_roid is borked")
        }
    }

    pub fn gen_eid(&self) -> u32 {
        let mut rng = rand::thread_rng();
        let mut eid = rng.gen_range(1..=u32::MAX);
        let mut retry = 0;
        while
            self.display_entities.iter()
                .any(|(id, _)| *id == eid)
            || self.users.iter()
                .any(|(_, u)| u.eid != 0 && u.eid == eid)
            {
            eid = rng.gen_range(1..=u32::MAX);
            retry += 1;
            if retry > 50 {
                panic!("can not assign an eid");
            }
        }
        eid
    }

    pub fn tick(&mut self, tick_count: usize) {
        let queue_size = self.processes.len();
        let mut ticks = 0;
        let delta_time = 0.018f32;
        let delta_time_s = delta_time * delta_time;
        /* 00  0,-12 */
        /* 01  7, 12 */
        /* 02 -7, 12 */
        // radius^2 = 193
        // radius = 13.892443989......
        //let ship_radius = 13.9;
        //let ship_radius2 = 193.0f32 * 4.0;
        let mut append_ship_uid = Vec::new();
        for (uid, user) in self.users.iter_mut() {
            let uid = *uid;
            if user.ident_time > 0 {
                user.ident_time -= 1;
            }
            let Some(ship_index) = &user.ship_index else {
                append_ship_uid.push(uid);
                continue;
            };
            //if self.collision_entities.len() == 0 { user.ident_time = 1; }
            let (_, phy) = self.physics_entities.get_mut(*ship_index).expect("ship index");
            let (_, ship_near) = self.display_entities.get_mut(*ship_index).expect("ship index");
            let ship = match ship_near {
                EntityKind::Ship(ship_near) => ship_near,
                _ => {
                    panic!("... at the disco, oh and the user vm is attached to something that is not a ship, oh no");
                }
            };
            let flight = &mut user.flight;
            let nav = &mut user.nav;
            let radar = &mut user.rad;
            ship.ident = user.ident_time > 0;
            ship.color = flight.color;
            radar.number_scan_returns = 0;
            for index in 0..6 {
                if let Some(near) = ship.near.get(index) {
                    radar.number_scan_returns += 1;
                    radar.scans[index] = (near.dist.clamp(0.0, 65535.0) as u16, 1, near.eid);
                } else {
                    radar.scans[index] = (0, 0, 0);
                }
            }
            let pos = phy.pos;
            let vel = phy.vel;
            let accel: Point2;
            let rot_x = phy.head_vec.crossed();
            let rot_y = phy.head_vec;
            let engine_limited = flight.engine & 15;
            let engine_on = engine_limited != 0;
            let gyro_abs = (flight.engine & (16|32)) == (16|32);
            let gyro_rel = (flight.engine & (16|32)) == 16;
            if gyro_abs && flight.req_heading < 0x8000 {
                let req = (flight.req_heading & 0x7fff) as f32 * 0.000030517578125;
                let delta = (req + 0.5 - phy.heading) % 1.0 - 0.5;
                const NYOOM: f32 = 4.5;
                phy.spin = (delta * 8.0).clamp(-NYOOM, NYOOM); 
                //eprintln!("{:4x} {:1.7} {:1.7} {:1.7} {:1.7}",
                //    flight.req_heading, req,
                //    phy.heading, delta, phy.spin);
            }
            // TODO try to pick the shorter of two spins about the rotation axis
            // instead of biasing to zero
            if gyro_rel {
                phy.spin = (flight.req_heading as i16 as f32) * 0.00390625;
            }
//       -1.0                     0x0000 (0.0, 1.0)
//       +Y         (-0.7, 0.7)      ^
//       /\                  0x7000  |  0x1000 (0.7, 0.7)
//      /  \1.0 (-1.0, 0.0)        \ | /
//   -X/    \+X          0x6000 <----*----> 0x2000 (1.0, 0.0)
//    /      \                     / | \
//    +-|--|-+  (-0.7, -0.7) 0x5000  |  0x3000 (0.7, -0.7)
//       -Y                          v
//                                0x4000 (0.0, -1.0)
            let rel_vel = Point2::new(vel.dot(rot_x), vel.dot(rot_y));
            flight.current_compass = ((phy.heading * 32768.0).round() as i32 as u16) & 0x7fff;
            flight.current_vel_x = (rel_vel.x * 256.0).round().clamp(-32768.0, 32767.0) as i16 as u16;
            flight.current_vel_y = (rel_vel.y * 256.0).round().clamp(-32768.0, 32767.0) as i16 as u16;
            if engine_on {
                let flight_req_vel = Point2::new(
                    flight.req_vel_x as i16 as f32,
                    flight.req_vel_y as i16 as f32);
                let flight_cur_vel = Point2::new(
                    flight.current_vel_x as i16 as f32,
                    flight.current_vel_y as i16 as f32);
                let delta = (flight_req_vel - flight_cur_vel) * 0.00390625;
                // println!("ship: {:8.2},{:8.2} {:8.2},{:8.2} {:8.2},{:8.2} h{:04x}, s{:6.2} {:04x}:{:04x} {:6.2} {:6.2}",
                //     pos.x, pos.y, rel_vel.x, rel_vel.y,
                //     accel.x, accel.y,
                //     flight.current_compass, phy.spin,
                //     flight.req_vel_x, flight.req_vel_y,
                //     delta.x, delta.y,
                //     );
                const MAIN_THRUST: f32 = 2.5f32;
                const AUX_THRUST: f32 = 0.25f32;
                if 15 != engine_limited {
                    let delta = Point2::new(if delta.x < 0.0 {
                        // thrust towards -X
                        // aka the +X thruster
                        if 0 != engine_limited & 4 {
                            delta.x.clamp(-AUX_THRUST, 0.0)
                        } else { 0.0 }
                    } else {
                        // thrust towards +X
                        // aka the -X thruster
                        if 0 != engine_limited & 8 {
                            delta.x.clamp(0.0, AUX_THRUST)
                        } else { 0.0 }
                    },
                    if delta.y < 0.0 {
                        // thrust towards -Y
                        // aka the +Y thruster
                        if 0 != engine_limited & 1 {
                            delta.y.clamp(-AUX_THRUST, 0.0)
                        } else { 0.0 }
                    } else {
                        // thrust towards +Y
                        // aka the -Y thruster aka main engine
                        if 0 != engine_limited & 2 {
                            delta.y.clamp(0.0, MAIN_THRUST)
                        } else { 0.0 }
                    });
                    accel = Point2::new(delta.dot(rot_x), delta.dot(rot_y));
                } else {
                    let delta = delta * Point2::new(AUX_THRUST, if delta.y < 0.0 { AUX_THRUST } else { MAIN_THRUST });
                    accel = Point2::new(delta.dot(rot_x), delta.dot(rot_y));
                }
            } else {
                accel = Point2::default();
            }
            nav.current_ship_x = pos.x.round().clamp(-32768.0, 32767.0) as i16 as u16;
            nav.current_ship_y = pos.y.round().clamp(-32768.0, 32767.0) as i16 as u16;
            if nav.target_select == 0 {
                // TODO the point should be selected relative to the
                // shortest path across wrapped screen space
                let nav_target_screen = Point2::new(
                    nav.target_screen_x as i16 as f32,
                    nav.target_screen_y as i16 as f32
                );
                let target_point = nav_target_screen - pos;
                let rel_target_point = Point2::new(target_point.dot(rot_x), target_point.dot(rot_y));
                const NOT_QUITE_RADIANS_ANYMORE: f32 = f32::consts::TAU.recip();
                let rel_heading = (rel_target_point.x).atan2(-rel_target_point.y) * NOT_QUITE_RADIANS_ANYMORE;
                let abs_heading = (target_point.x).atan2(target_point.y) * NOT_QUITE_RADIANS_ANYMORE;
                let i_rel_heading = ((rel_heading * 32768.0).round() as i32 & 0x7fff) as u16;
                let i_abs_heading = ((abs_heading * 32768.0).round() as i32 & 0x7fff) as u16;
                (
                    nav.target_rel_dist_x,
                    nav.target_rel_dist_y,
                    nav.target_rel_vel_x,
                    nav.target_rel_vel_y,
                    nav.target_rel_heading_to,
                    nav.target_rel_heading_fro,
                    nav.target_abs_heading_to,
                    nav.target_abs_heading_fro,
                ) = (
                    rel_target_point.x.round().clamp(-32768.0, 32767.0) as i16 as u16,
                    rel_target_point.y.round().clamp(-32768.0, 32767.0) as i16 as u16,
                    (-rel_vel.x * 256.0).round().clamp(-32768.0, 32767.0) as i16 as u16,
                    (-rel_vel.y * 256.0).round().clamp(-32768.0, 32767.0) as i16 as u16,
                    0x4000u16.wrapping_sub(i_rel_heading) & 0x7fff,
                    i_rel_heading.wrapping_neg() & 0x7fff,
                    0x4000u16.wrapping_sub(i_abs_heading) & 0x7fff,
                    i_abs_heading.wrapping_neg() & 0x7fff,
                );
            }
            phy.accel = accel;
        }
        for (_, phy) in self.physics_entities.iter_mut() {
            let mut pos = phy.pos;
            let mut vel = phy.vel;
            let accel = phy.accel;
            pos += vel * delta_time + accel * delta_time_s;
            vel = vel + accel * delta_time;
            let vel_abs = vel.length();
            if vel_abs > 1024.0 {
                vel = vel * vel_abs.recip() * 1024.0;
            }
            if pos.x < 0.0 { pos.x += RIGHT_EDGE; }
            if pos.x > RIGHT_EDGE { pos.x -= RIGHT_EDGE; }
            if pos.y < 0.0 { pos.y += BOTTOM_EDGE; }
            if pos.y > BOTTOM_EDGE { pos.y -= BOTTOM_EDGE; }
            phy.heading = (phy.heading + phy.spin * delta_time).fract();
            let (head_s, head_c) = (phy.heading * f32::consts::TAU).sin_cos();
            phy.head_vec = Point2::new(head_s, -head_c);
            phy.pos = pos;
            phy.vel = vel;
            phy.accel = Point2::default();
        }
        for uid in append_ship_uid {
            let (ship_index, eid, phy, _) =
                self.instance_ship();
            phy.randomize_position();
            let user = self.users.get_mut(&uid).unwrap();
            user.ship_index = Some(ship_index);
            user.eid = eid;
        }
        let entity_count = self.physics_entities.len();
        const SHIP_RADIUS: f32 = 10.0;
        const ROID_RADIUS: f32 = 15.0;
        for (_, lhs_ent) in self.display_entities.iter_mut() {
            match lhs_ent {
                EntityKind::Ship(ship) => {
                    ship.near.clear();
                    ship.narrow = None;
                    ship.ray = None;
                }
                _ => {}
            }
        }
        let mut phy_slice = self.physics_entities.as_mut_slice();
        let mut ent_slice = self.display_entities.as_mut_slice();
        let mut lhs_count = 0;
        while let (Some((
                (lhs_eid, lhs_phy),
                rhs_slice)
            ), Some((
                (lhs_ent_eid, lhs_ent),
                rhs_ent_slice
            ))) = (phy_slice.split_first_mut(), ent_slice.split_first_mut()) {
            assert_eq!(*lhs_eid, *lhs_ent_eid);
            let lhs_eid = *lhs_eid;
            let lhs_index = lhs_count;
            lhs_count += 0;
            phy_slice = rhs_slice;
            ent_slice = rhs_ent_slice;
            let lhs_radius: f32;
            let mut lhs_roid;
            let mut lhs_ship = match lhs_ent {
                EntityKind::Ship(ship) => {
                    lhs_radius = SHIP_RADIUS;
                    lhs_roid = None;
                    Some(ship)
                }
                EntityKind::Roid(roid) => {
                    lhs_radius = roid.scale as f32;
                    lhs_roid = Some(roid);
                    None
                }
            };
            //if lhs_index == 0 { unsafe{&mut *self.collision_entities[0]}.ident_time = 50; }
            for (
                (rhs_eid, rhs_phy),
                (rhs_ent_eid, ref mut rhs_ent)
                ) in phy_slice.iter_mut().zip(ent_slice.iter_mut()) {
                let rhs_eid = *rhs_eid;
                assert_eq!(rhs_eid, *rhs_ent_eid);
                let rhs_radius;
                let rhs_roid;
                let rhs_ship = match rhs_ent {
                    EntityKind::Ship(ship) => {
                        rhs_radius = SHIP_RADIUS;
                        rhs_roid = None;
                        Some(ship)
                    }
                    EntityKind::Roid(roid) => {
                        rhs_radius = roid.scale as f32;
                        rhs_roid = Some(roid);
                        None
                    }
                };
                let mut lhs_pos = lhs_phy.pos.clone();
                let mut rhs_pos = rhs_phy.pos.clone();
                let mut lhs_vel = lhs_phy.vel.clone();
                let mut rhs_vel = rhs_phy.vel.clone();
                let wrapped_dist = evil_point_wrapping_diff_function(lhs_pos, rhs_pos);

                let dist = wrapped_dist.length();
                if lhs_ship.is_some() || rhs_ship.is_some() {
                    let l_diff = (wrapped_dist).normal();
                    let l_cosine = lhs_phy.head_vec.dot(-l_diff);
                    let r_cosine = rhs_phy.head_vec.dot(l_diff);
                    if let Some(lhs_ship) = lhs_ship.as_mut() {
                        let l_nav = NavEntry {
                            dist,
                            eid: rhs_eid,
                            pos: rhs_pos,
                            sine_norm: lhs_phy.head_vec.crossed().dot(-l_diff),
                            cosine_norm: l_cosine,
                            r_cosine_norm: r_cosine,
                        };
                        let mut l_index = 0;
                        let near = &mut lhs_ship.near;
                        if l_cosine > 0.0 {
                            let cast_dist = (l_nav.sine_norm * dist).abs();
                            if cast_dist <= rhs_radius {
                                if let Some(ray) = &lhs_ship.ray {
                                    if ray.dist > dist {
                                        lhs_ship.ray = Some(l_nav.clone())
                                    }
                                } else {
                                    lhs_ship.ray = Some(l_nav.clone())
                                }
                                if dist < 100.0 {
                                    if let Some(roid) = rhs_roid {
                                        if roid.health > 0 {
                                            roid.health -= 1;
                                        }
                                    }
                                }
                            }
                        }
                        if l_cosine > 0.5 {
                            if let Some(narrow) = &lhs_ship.narrow {
                                if l_cosine + r_cosine > narrow.cosine_norm + narrow.r_cosine_norm {
                                    lhs_ship.narrow = Some(l_nav.clone());
                                }
                            } else {
                                lhs_ship.narrow = Some(l_nav.clone());
                            }
                        }
                        while l_index < near.len() && l_index < 8 {
                            let l_item = &near[l_index];
                            if l_item.dist >= dist { break }
                            l_index += 1;
                        }
                        if l_index < 8 {
                            near.insert(l_index, l_nav);
                            if near.len() >= 8 { near.pop(); }
                        }
                    }
                    if let Some(rhs_ship) = rhs_ship {
                        let mut l_index = 0;
                        let r_nav = NavEntry {
                            dist,
                            eid: lhs_eid,
                            pos: lhs_pos,
                            sine_norm: rhs_phy.head_vec.crossed().dot(l_diff),
                            cosine_norm: r_cosine,
                            r_cosine_norm: l_cosine,
                        };
                        let near = &mut rhs_ship.near;
                        if r_cosine > 0.0 {
                            let cast_dist = (r_nav.sine_norm * dist).abs();
                            if cast_dist <= lhs_radius {
                                if let Some(ray) = &rhs_ship.ray {
                                    if ray.dist > dist {
                                        rhs_ship.ray = Some(r_nav.clone())
                                    }
                                } else {
                                    rhs_ship.ray = Some(r_nav.clone())
                                }
                                if dist < 100.0 {
                                    if let Some(roid) = &mut lhs_roid {
                                        if roid.health > 0 {
                                            roid.health -= 1;
                                        }
                                    }
                                }
                            }
                        }
                        if r_cosine > 0.5 {
                            if let Some(narrow) = &rhs_ship.narrow {
                                if r_cosine + l_cosine > narrow.cosine_norm + narrow.r_cosine_norm {
                                    rhs_ship.narrow = Some(r_nav.clone());
                                }
                            } else {
                                rhs_ship.narrow = Some(r_nav.clone());
                            }
                        }
                        while l_index < near.len() && l_index < 8 {
                            let l_item = &near[l_index];
                            if l_item.dist >= dist { break }
                            l_index += 1;
                        }
                        if l_index < 8 {
                            near.insert(l_index, r_nav);
                            if near.len() >= 8 { near.pop(); }
                        }
                    }
                }
                let intercept = lhs_radius + rhs_radius;
                if dist < intercept {
                    let diff = intercept - dist;
                    let lr_norm = (rhs_pos - lhs_pos).normal();
                    let lr_tan = Point2::new(lr_norm.y, -lr_norm.x);
                    // if this is < 1.0, then energy wil be lost in each collision
                    let vel_disipation_alpha = 1.0;
                    let l_vel_dot = lhs_vel.dot(lr_norm) * vel_disipation_alpha;
                    let r_vel_dot = rhs_vel.dot(lr_norm) * vel_disipation_alpha;
                    let l_tan_vel_dot = (lhs_vel).dot(lr_tan) * vel_disipation_alpha;
                    let r_tan_vel_dot = (rhs_vel).dot(-lr_tan) * vel_disipation_alpha;
                    let d_vel_dot = lhs_vel.normal().dot(-rhs_vel.normal());
                    let l_impulse = lr_norm * l_vel_dot;
                    let r_impulse = lr_norm * r_vel_dot;
                    const UNSPIN: f32 = (f32::consts::TAU * SHIP_RADIUS).recip();
                    let maybe_friction = 0.5f32;
                    let l_spin = lhs_phy.spin.lerp(-rhs_phy.spin, maybe_friction) + (l_tan_vel_dot - r_tan_vel_dot) * d_vel_dot * UNSPIN;
                    let r_spin = rhs_phy.spin.lerp(-lhs_phy.spin, maybe_friction) + (r_tan_vel_dot - l_tan_vel_dot) * d_vel_dot * -UNSPIN;
                    self.collision_events.push_back(Hit {
                        pos_normal: lr_norm,
                        lhs_pos, lhs_vel,
                        lhs_spin: lhs_phy.spin,
                        l_impulse,
                        rhs_pos, rhs_vel,
                        rhs_spin: rhs_phy.spin,
                        r_impulse,
                    });
                    if self.collision_events.len() > 20 {
                        self.collision_events.pop_front();
                    }
                    lhs_vel += r_impulse - l_impulse;
                    rhs_vel += l_impulse - r_impulse;
                    // if lhs_index == 0 {
                    //     println!("ow! {rhs_index} t={lr_tan} ld={l_tan_vel_dot:6.5} rd={r_tan_vel_dot:6.5}");
                    // }
                    lhs_pos += lr_norm * (diff * -0.5);
                    rhs_pos += lr_norm * (diff * 0.5);
                    lhs_phy.pos = lhs_pos;
                    rhs_phy.pos = rhs_pos;
                    lhs_phy.vel = lhs_vel;
                    rhs_phy.vel = rhs_vel;
                    lhs_phy.spin = l_spin;
                    rhs_phy.spin = r_spin;
                    // collision response... maybe
                    // maybe possible ways of doing this
                    // dot the velocities (maybe)
                    // bounce the ships relative to the positions and velocities
                    // velocity exchange based on the dot
                    //
                }
            }
        }
        let mut energy = 0f64;
        for (_, lhs_phy) in self.physics_entities.iter() {
            energy += lhs_phy.vel.length2() as f64;
        }
        //eprint!("ENERGY: {energy}\r");
        let mut removals = Vec::new();
        for (index, (_, ent)) in self.display_entities.iter_mut().enumerate() {
            match ent {
                EntityKind::Roid(roid) => {
                    if roid.health == 0 {
                        if roid.scale < 4 {
                            removals.push(index);
                        } else {
                            roid.scale -= 1;
                            roid.health = roid.scale as u32 * 16;
                        }
                    }
                }
                _ => {}
            }
        }
        if !removals.is_empty() {
            removals.sort_by(|a, b| b.cmp(a));
            let mut last_r = usize::MAX;
            for r in removals {
                assert!(r < last_r);
                last_r = r;
                self.display_entities.swap_remove(r);
                self.physics_entities.swap_remove(r);
            }
            for (_, user) in self.users.iter_mut() {
                let Some(ship_index) = user.ship_index.clone() else {
                    continue
                };
                if ship_index >= self.physics_entities.len()
                    || self.physics_entities[ship_index].0 != user.eid {
                    user.ship_index = self.physics_entities
                        .iter().position(|(eid, _)| *eid == user.eid);
                }
            }
        }
        while ticks < tick_count {
            let mut proc_index = 0;
            while proc_index < queue_size {
                if let Some(user_proc) = self.processes.pop_front() {
                    let mut procs = unsafe {[
                        (*user_proc).proc.as_mut(),
                        (*user_proc).agent.as_mut(),
                    ]};
                    let mut still_running = false;
                    let mut ctx = Cycle {
                        vm: self,
                        user: user_proc,
                    };
                    for proc in procs.iter_mut() {
                        if proc.is_running {
                            match proc.cycle(&mut ctx) {
                                Ok(()) => {}
                                Err(_) => { proc.is_running = false; }
                            }
                        }
                    }
                    for proc in procs {
                        if proc.is_running { still_running = true; }
                    }
                    if still_running {
                        // reschedule
                        self.processes.push_back(user_proc);
                    }
                    proc_index += 1;
                } else { break }
            }
            ticks += 1;
        }
    }

    pub fn delta_encode(&mut self) -> Arc<Vec<u8>> {
        let mut out: Vec<u8> = Vec::with_capacity(0x2000);
        let mut offset = 0u32;
        let mut runlength = 0u32;
        let mut runpos = 0usize;
        for (val, old) in self.memory.iter_mut() {
            const MEMSIZE: u32 = 1;
            if val == old { // the words are similar
                let newoffset = offset + MEMSIZE;
                if runlength > 0 {
                    // writes the length into the current
                    // header
                    out[runpos] = runlength as u8;
                    // close the current run
                    runlength = 0;
                }
                offset = newoffset;
            } else { // the words differ
                *old = *val;
                // add a header if we didn't write one yet
                if runlength == 0 {
                    if offset > u8::MAX as u32 {
                        out.push(3); // offset nn
                        out.push(offset as u8);
                        out.push((offset >> 8) as u8);
                        out.push(1); // copy n
                    } else if offset == 0 {
                        out.push(1); // copy n
                    } else {
                        // "offset n, copy n"
                        out.push(2);
                        out.push(offset as u8);
                    }
                    runpos = out.len();
                    out.push(0u8); // placeholder for runlength
                }
                // encode the word
                out.push(*val as u8);
                out.push((*val >> 8) as u8);
                runlength += MEMSIZE;
                offset = 0; // from last similar word
                if runlength == u8::MAX as u32 {
                    out[runpos] = runlength as u8;
                    runpos = !0;
                    runlength = 0;
                }
            }
        }
        if runlength > 0 {
            out[runpos] = runlength as u8;
        }
        out.reserve(1 + 11 * self.users.len());
        out.push(4); // prepare to update the ships
        for (_ , user) in self.users.iter_mut() {
            let Some(ship_index) = user.ship_index else {
                todo!("VM without a ship, maybe")
            };
            let (_, phy) = &self.physics_entities[ship_index];
            let (_, ship) = &self.display_entities[ship_index];
            let ship: &Ship = ship.try_into().expect("user attached to Ship");
            let x = phy.pos.x as i16 as u16;
            let y = phy.pos.y as i16 as u16;
            let h = (phy.heading * 32768.0) as i16 as u16;
            let c = ship.color;
            if ship.ident {
                out.push(6); // with IDENT
            } else {
                out.push(5); // simple update
            }
            out.extend_from_slice(&x.to_le_bytes());
            out.extend_from_slice(&y.to_le_bytes());
            out.extend_from_slice(&h.to_le_bytes());
            out.extend_from_slice(&c.to_le_bytes());
            out.extend_from_slice(&user.eid.to_le_bytes());
            if user.requested_fields != 0 {
                out.push(8); // with user_login
                out.push(user.requested_fields as u8);
                if user.requested_fields & 2 != 0 {
                    out.push(
                        if user.proc.is_running {1} else {0}
                        | if user.agent.is_running {2} else {0}
                    );
                    out.extend_from_slice(&user.proc.ins_ptr.x.to_le_bytes());
                    out.extend_from_slice(&user.proc.sleep_for.to_le_bytes());
                    out.extend_from_slice(&user.agent.ins_ptr.x.to_le_bytes());
                    out.extend_from_slice(&user.agent.sleep_for.to_le_bytes());
                }
                if user.requested_fields & 1 != 0 {
                    out.push(user.user_login.len() as u8);
                    out.extend(user.user_login.bytes());
                    out.push(user.user_name.len() as u8);
                    out.extend(user.user_name.bytes());
                }
                user.requested_fields &= !1;
            }
            for item in ship.near.iter() {
                out.push(9);
                out.extend_from_slice(&item.pos.x.to_le_bytes());
                out.extend_from_slice(&item.pos.y.to_le_bytes());
                out.extend_from_slice(&item.dist.to_le_bytes());
                out.extend_from_slice(&item.sine_norm.to_le_bytes());
                out.extend_from_slice(&item.cosine_norm.to_le_bytes());
            }
            if let Some(item) = &ship.narrow {
                out.push(10);
                out.extend_from_slice(&item.pos.x.to_le_bytes());
                out.extend_from_slice(&item.pos.y.to_le_bytes());
                out.extend_from_slice(&item.dist.to_le_bytes());
                out.extend_from_slice(&item.eid.to_le_bytes());
                out.extend_from_slice(&item.sine_norm.to_le_bytes());
                out.extend_from_slice(&item.cosine_norm.to_le_bytes());
                out.extend_from_slice(&item.r_cosine_norm.to_le_bytes());
            }
            if let Some(item) = &ship.ray {
                out.push(12);
                out.extend_from_slice(&item.pos.x.to_le_bytes());
                out.extend_from_slice(&item.pos.y.to_le_bytes());
                out.extend_from_slice(&item.dist.to_le_bytes());
                out.extend_from_slice(&item.eid.to_le_bytes());
                out.extend_from_slice(&item.sine_norm.to_le_bytes());
                out.extend_from_slice(&item.cosine_norm.to_le_bytes());
                out.extend_from_slice(&item.r_cosine_norm.to_le_bytes());
            }
        }
        let entity_count = self.display_entities.len();
        for index in 0..entity_count {
            let (_, phy) = &self.physics_entities[index];
            let (_, kind) = &self.display_entities[index];
            let x = phy.pos.x as i16 as u16;
            let y = phy.pos.y as i16 as u16;
            let h = (phy.heading * 32768.0) as i16 as u16;
            let kind_id: u8;
            match kind {
                EntityKind::Ship(_) => continue,
                EntityKind::Roid(_) => {
                    kind_id = 1;
                }
            };
            out.push(11);
            out.push(kind_id);
            out.extend_from_slice(&x.to_le_bytes());
            out.extend_from_slice(&y.to_le_bytes());
            out.extend_from_slice(&h.to_le_bytes());
            out.extend_from_slice(&0u16.to_le_bytes());
            match kind {
                EntityKind::Ship(_) => {}
                EntityKind::Roid(roid) => {
                    out.push(roid.scale);
                    out.push(roid.material);
                }
            };
        }
        if !self.collision_events.is_empty() {
            for hit in self.collision_events.iter() {
                out.push(7);
                out.extend_from_slice(&hit.pos_normal.x.to_le_bytes());
                out.extend_from_slice(&hit.pos_normal.y.to_le_bytes());
                out.extend_from_slice(&hit.lhs_pos.x.to_le_bytes());
                out.extend_from_slice(&hit.lhs_pos.y.to_le_bytes());
                out.extend_from_slice(&hit.lhs_vel.x.to_le_bytes());
                out.extend_from_slice(&hit.lhs_vel.y.to_le_bytes());
                out.extend_from_slice(&hit.lhs_spin.to_le_bytes());
                out.extend_from_slice(&hit.rhs_pos.x.to_le_bytes());
                out.extend_from_slice(&hit.rhs_pos.y.to_le_bytes());
                out.extend_from_slice(&hit.rhs_vel.x.to_le_bytes());
                out.extend_from_slice(&hit.rhs_vel.y.to_le_bytes());
                out.extend_from_slice(&hit.rhs_spin.to_le_bytes());
                out.extend_from_slice(&hit.l_impulse.x.to_le_bytes());
                out.extend_from_slice(&hit.l_impulse.y.to_le_bytes());
                out.extend_from_slice(&hit.r_impulse.x.to_le_bytes());
                out.extend_from_slice(&hit.r_impulse.y.to_le_bytes());
            }
            self.collision_events.clear();
        }
        Arc::new(out)
    }
}

pub fn vm_write(split: &mut std::str::SplitWhitespace, user: &mut dyn VMAccessPriv, core_id: u8, start_addr: u16) {
    let mut val: u16 = 0;
    let mut addr = start_addr;
    let order = [12u32,8,4,0];
    let unorder = [0, 12u32,8,4,0];
    let mut ofs_index = 0u32;
    let mut command_break = false;
    let mut last_written = 0u16;
    for omnom in split {
        for bite in omnom.chars() {
            if let Some(hex_val) = match bite {
                '0'..='9' => Some((bite as u8 - b'0') as u16),
                // abcdef
                'A'..='F' => Some((bite as u8 - b'A' + 10) as u16),
                'a'..='f' => Some((bite as u8 - b'a' + 10) as u16),
                // uvwxyz
                'U'..='Z' => Some((bite as u8 - b'U' + 10) as u16),
                'u'..='z' => Some((bite as u8 - b'u' + 10) as u16),
                // skip forward in the address space
                // by N
                'ᚢ' => {
                    let ofs = unorder[ofs_index as usize];
                    val >>= ofs;
                    if val == 0 { val = 1; }
                    addr = addr.wrapping_add(val);
                    ofs_index = 0;
                    val = 0;
                    None
                }
                // skip forward a word without writting
                // and without affecting input
                'ᚨ' => {
                    addr = addr.wrapping_add(1);
                    None
                }
                // write 0 words, N times
                'ᚠ' => {
                    let ofs = unorder[ofs_index as usize];
                    val >>= ofs;
                    if val == 0 { val = 1; }
                    while val > 0 {
                        user.write_priv(core_id, addr, 0);
                        addr = addr.wrapping_add(1);
                        val -= 1;
                    }
                    ofs_index = 0;
                    val = 0;
                    None
                }
                // repeat the "last written" value 1 or N times
                'ᚱ' => {
                    let ofs = unorder[ofs_index as usize];
                    val >>= ofs;
                    if val == 0 { val = 1; }
                    while val > 0 {
                        user.write_priv(core_id, addr, last_written);
                        addr = addr.wrapping_add(1);
                        val -= 1;
                    }
                    ofs_index = 0;
                    val = 0;
                    None
                }
                // right align and write current value
                '×' => {
                    let ofs = unorder[ofs_index as usize];
                    val >>= ofs;
                    last_written = val;
                    user.write_priv(core_id, addr, val);
                    addr = addr.wrapping_add(1);
                    ofs_index = 0;
                    val = 0;
                    None
                },
                // left align and write current value
                'ᚲ' => {
                    last_written = val;
                    user.write_priv(core_id, addr, val);
                    addr = addr.wrapping_add(1);
                    ofs_index = 0;
                    val = 0;
                    None
                }
                // alternate hex data, 0-F equiv
                // ᚺᚾ ᛁᛃ ᛈᛇ ᛉᛊ ᛏᛒ ᛖᛗ ᛚᛜ ᛞᛟ
                'ᚺ' => Some(0), 'ᚾ' => Some(1), 'ᛁ' => Some(2), 'ᛃ' => Some(3),
                'ᛈ' => Some(4), 'ᛇ' => Some(5), 'ᛉ' => Some(6), 'ᛊ' => Some(7),
                'ᛏ' => Some(8), 'ᛒ' => Some(9), 'ᛖ' => Some(10), 'ᛗ' => Some(11),
                'ᛚ' => Some(12), 'ᛜ' => Some(13), 'ᛞ' => Some(14), 'ᛟ' => Some(15),
                '!' => { command_break = true; None }
                _ => None
            } {
                let ofs = order[ofs_index as usize];
                val |= hex_val << ofs;
                ofs_index += 1;
            }
            if ofs_index >= 4 {
                last_written = val;
                user.write_priv(core_id, addr, val);
                val = 0;
                addr = addr.wrapping_add(1);
                ofs_index = 0;
            }
        }
        if command_break { break }
    }
    if ofs_index > 0 {
        user.write_priv(core_id, addr, val);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn saturates() {
        let a: u8 = 0x60u8;
        let b: u8 = 0xe0u8;
        assert_eq!(0x80u16, (b as i8).saturating_sub(a as i8) as u8 as u16);
        assert_eq!(0xffu16, b.saturating_add(a) as u16);
        assert_eq!(0x40u16, b.wrapping_add(a) as u16);
    }
    #[test]
    fn how_to_fp_convert() {
        let v = -31024.0f32;
        let e = v as i16 as u16;
        assert_eq!(e, 0x86D0);
    }
    #[test]
    fn shifts() {
        let rval = VMRegister{ x: 0x1111, y:0x8181, z:0, w:0 };
        let lval = VMRegister{ x: 0x0104, y:0x0407, z:0, w:0 };
        let x =
           (((rval.index8(0) as i8) >> (lval.index8(0) & 7)) as u8 as u16)
        | ((((rval.index8(1) as i8) >> (lval.index8(1) & 7)) as u8 as u16) << 8);
        let y =
           (((rval.index8(2) as i8) >> (lval.index8(2) & 7)) as u8 as u16)
        | ((((rval.index8(3) as i8) >> (lval.index8(3) & 7)) as u8 as u16) << 8);
        assert_eq!(x, 0x0801);
        assert_eq!(y, 0xf8ff);
    }
    #[test]
    fn ins_parse() -> Result<(), ()> {
        assert_eq!(Opcode::parse(0x3214), Opcode::Move(RegIndex::C2, RegIndex::C3, 1));
        assert_eq!(Opcode::parse(0x3215), Opcode::Swizzle(RegIndex::C3, Swizzle::Y, Swizzle::X, Swizzle::Z, Swizzle::X));
        assert_eq!(Opcode::parse(0x3206), Opcode::Load(RegIndex::C2, RegIndex::C3, 3));
        assert_eq!(Opcode::parse(0x32C6), Opcode::Load(RegIndex::C2, RegIndex::C3, 0));
        assert_eq!(Opcode::parse(0x3216), Opcode::LoadInc(RegIndex::C2, RegIndex::C3, 3));
        assert_eq!(Opcode::parse(0x3226), Opcode::Gather(RegIndex::C2, RegIndex::C3, 3));
        assert_eq!(Opcode::parse(0x3236), Opcode::GatherInc(RegIndex::C2, RegIndex::C3, 3));
        assert_eq!(Opcode::parse(0x3208), Opcode::Add8(RegIndex::C2, RegIndex::C3));
        assert_eq!(Opcode::parse(0x3218), Opcode::Sub8(RegIndex::C2, RegIndex::C3));
        assert_eq!(Opcode::parse(0x3228), Opcode::RSub8(RegIndex::C2, RegIndex::C3));
        assert_eq!(Opcode::parse(0x3238), Opcode::Eq8(RegIndex::C2, RegIndex::C3));
        assert_eq!(Opcode::parse(0x3248), Opcode::Carry8(RegIndex::C2, RegIndex::C3));
        assert_eq!(Opcode::parse(0x3258), Opcode::LessU8(RegIndex::C2, RegIndex::C3));
        assert_eq!(Opcode::parse(0x3268), Opcode::GreaterU8(RegIndex::C2, RegIndex::C3));
        assert_eq!(Opcode::parse(0x3278), Opcode::NotEq8(RegIndex::C2, RegIndex::C3));
        assert_eq!(Opcode::parse(0x3288), Opcode::AddSat8(RegIndex::C2, RegIndex::C3));
        assert_eq!(Opcode::parse(0x3298), Opcode::SubSat8(RegIndex::C2, RegIndex::C3));
        assert_eq!(Opcode::parse(0x32a8), Opcode::RSubSat8(RegIndex::C2, RegIndex::C3));
        assert_eq!(Opcode::parse(0x32b8), Opcode::GreaterEqU8(RegIndex::C2, RegIndex::C3));
        assert_eq!(Opcode::parse(0x32c8), Opcode::AddOver8(RegIndex::C2, RegIndex::C3));
        assert_eq!(Opcode::parse(0x32d8), Opcode::SubOver8(RegIndex::C2, RegIndex::C3));
        assert_eq!(Opcode::parse(0x32e8), Opcode::RSubOver8(RegIndex::C2, RegIndex::C3));
        assert_eq!(Opcode::parse(0x32f8), Opcode::LessEqU8(RegIndex::C2, RegIndex::C3));
        //
        assert_eq!(Opcode::parse(0x3209), Opcode::Add16(RegIndex::C2, RegIndex::C3));
        Ok(())
    }
    fn vm_set_shared(vm: &mut SimulationVM, to_shared: &[u16], offset: usize) {
        for (index, &value) in to_shared.iter().enumerate() {
            vm.memory[index + offset].0 = value;
        }
    }
    fn vm_wait_run(vm: &mut SimulationVM) -> (&[(u16, u16); MEM_SHARED_SIZE_U], &Box<WaveProc>) {
        vm.user_run(0);
        let mut t = 0;
        while t < 10000 {
            vm.tick(40);
            vm.tick(40);
            let u = vm.users.get(&0).expect("thread 0");
            if !u.proc.is_running { break }
            t += 40;
        }
        let u = vm.users.get(&0).expect("thread 0");
        assert!(!u.proc.is_running);
        (&vm.memory, &u.proc)
    }

    fn vm_setup(to_write: &[u16], to_code: &[u16]) -> Box<SimulationVM> {
        let mut vm = SimulationVM::new();
        let user = vm.user_new(0);
        for (index, &value) in to_write.iter().enumerate() {
            user.write_priv(0, index as u16, value);
        }
        for (index, &value) in to_code.iter().enumerate() {
            user.write_priv(0, 0x40 + index as u16, value);
        }
        vm
    }

    #[test]
    fn ins_wselect() {
        let to_write = &[
            1,2,4,8,
            0x10,0x10,0x10,0x10,
        ];
        let to_code = &[
            0x8001, // WMove.x r0, c0
            0x8935, // Swizzle.zyxw r0
            0x8041, // WMove.y r0, c0
            0x8935, // Swizzle.zyxw r0
            0x8081, // WMove.z r0, c0
            0x8935, // Swizzle.zyxw r0
            0x80c1, // WMove.w r0, c0
            //0x8935, // Swizzle.zyxw r0
            0x9021, // WAdd.x r1, c0
            0x9061, // WAdd.y r1, c0
            0x90a1, // WAdd.z r1, c0
            0x90e1, // WAdd.w r1, c0
            0xa104, // Move r2, c1
            0xa031, // WSub.x r2, c0
            0xa071, // WSub.y r2, c0
            0xa0b1, // WSub.z r2, c0
            0xa0f1, // WSub.w r2, c0
            0xf074, // Move.w ri, c0
            0xb104, // Move r3, c1
            0xc004, // Move r4, c0
            0xd004, // Move r5, c0
            0xe004, // Move r6, c0
            0xbc11, // WSwap.x r3, r4
            0xbd51, // WSwap.y r3, r5
            0xbe91, // WSwap.z r3, r6
            0xbfd1, // WSwap.w r3, r7
        ];
        let mut vm = vm_setup(to_write, to_code);
        let to_shared = &[ ];
        vm_set_shared(&mut vm, to_shared, 0);
        let (_, proc) = vm_wait_run(&mut vm);
        let reg = proc.reg;
        let pc = proc.ins_ptr;
        assert_eq!(reg[0], VMRegister{x:8, y:4, z:2, w:1});
        assert_eq!(reg[1], VMRegister{x:15, y:0, z:0, w:0});
        assert_eq!(reg[2], VMRegister{x:1, y:16, z:16, w:16});
        assert_eq!(reg[3], VMRegister{x:8, y:16, z:16, w:16});
        assert_eq!(reg[4], VMRegister{x:16, y:2, z:4, w:8});
        assert_eq!(reg[5], VMRegister{x:1, y:1, z:4, w:8});
        assert_eq!(reg[6], VMRegister{x:1, y:2, z:2, w:8});
        assert_eq!(    pc, VMRegister{x:pc.x, y:0, z:0, w:4});
    }
    #[test]
    fn ins_mem_load() {
        let to_write = &[
            0,1,1,1,
            0x20, 2, 2, 2, // -> r0
            0x40, 3, 3, 3,
            MEM_SHARED_START, 0,0,0,
            0,0,0,0, 0,0,0,0, 0,0,0,0, 0,0,0,0,
            // r0
            4,4,4,4,
        ];
        let to_code = &[
            0x9006, // Load [c0], r1  move c0 to r1 via memory load
                    // r1 should be 0,1,1,1
            0xa106, // Load [c1], r2  move r0 to r2 via memory load
                    // r2 should be 4,4,4,4
            0xb206, // Load [c2], r3  move priv ins to r3
                    // r3 should be to_code[0..4]
            0xc306, // Load [c3], r4  move shared ins to r4 via cross load
                    // r4 should be to_shared[0..4]
            0xf304, // Move ri = c3
        ];
        let mut vm = vm_setup(to_write, to_code);
        let to_shared = &[
            0xd306, // Load [c3], r5  move shared ins to r5
                    // r5 should be to_shared[0..4]
            0xe106, // Load [c1], r6  move r0 to r6 via cross memory load
                    // r6 should be 4,4,4,4
            0x8206, // Load [c2], r0  move priv ins to r0 via cross memory load
                    // r0 should be to_code[0..4]
            0xf006, // Load [c0], ri  move c0 to r7 via cross memory load
                    // r7 should be 0,1,1,1 after halt
        ];
        vm_set_shared(&mut vm, to_shared, 0);
        let (_, proc) = vm_wait_run(&mut vm);
        let reg = proc.reg;
        let pc = proc.ins_ptr;
        // r1 should be 0,1,1,1
        // r2 should be 4,4,4,4
        // r3 should be to_code[0..4]
        // r4 should be to_shared[0..4]
        // r5 should be to_shared[0..4]
        // r6 should be 4,4,4,4
        // r0 should be to_code[0..4]
        // r7 should be 0,1,1,1 pointing at the halt
        assert_eq!(reg[1], VMRegister{x:0, y:1, z:1, w:1});
        assert_eq!(reg[2], VMRegister{x:4, y:4, z:4, w:4});
        assert_eq!(reg[3], VMRegister{x:to_code[0], y:to_code[1], z:to_code[2], w:to_code[3]});
        assert_eq!(reg[4], VMRegister{x:to_shared[0], y:to_shared[1], z:to_shared[2], w:to_shared[3]});
        assert_eq!(    pc, VMRegister{x:0, y:1, z:1, w:1});
        assert_eq!(reg[6], VMRegister{x:4, y:4, z:4, w:4});
        assert_eq!(reg[0], VMRegister{x:to_code[0], y:to_code[1], z:to_code[2], w:to_code[3]});
        assert_eq!(reg[5], VMRegister{x:to_shared[0], y:to_shared[1], z:to_shared[2], w:to_shared[3]});
    }
    #[test]
    fn ins_mem_store() {
        let to_write = &[
            // stored into shared:
            0x0307, // Store [c3], c0
            0x0407, // Store [c4], c0
            0, 0, // Halt
            MEM_SHARED_START, MEM_SHARED_START,
            MEM_SHARED_START, MEM_SHARED_START,
            MEM_PRIV_NV_START+0x20, MEM_PRIV_NV_START+0x20,
            MEM_PRIV_NV_START+0x20, MEM_PRIV_NV_START+0x20,
            MEM_SHARED_START+0x4, MEM_SHARED_START+0x4,
            MEM_SHARED_START+0x4, MEM_SHARED_START+0x4,
            MEM_PRIV_NV_START+0x24, MEM_PRIV_NV_START+0x24,
            MEM_PRIV_NV_START+0x24, MEM_PRIV_NV_START+0x24,
        ];
        let to_code = &[
            0x0107, // Store [c1], c0
            0x0207, // Store [c2], c0
            0xf104, // Move ri = c1
        ];
        let mut vm = vm_setup(to_write, to_code);
        let (vmm, proc) = vm_wait_run(&mut vm);
        assert!(proc.ins_ptr.x > MEM_SHARED_START);
        eprintln!("ins: {:x}", proc.ins_ptr.x);
        assert_eq!(
            (vmm[0x000].0, vmm[0x001].0, vmm[0x004].0, vmm[0x005].0),
            (to_write[0], to_write[1], to_write[0], to_write[1]) );
        let m = &proc.priv_mem;
        assert_eq!(m[0x20], to_write[0]);
        assert_eq!(m[0x21], to_write[1]);
        assert_eq!(m[0x24], to_write[0]);
        assert_eq!(m[0x25], to_write[1]);
    }
    #[test]
    fn ins_mem_store_inc() {
        let to_write = &[
            // stored into shared:
            0x0817, // Store [r0+], c0
            0x0917, // Store [r1+], c0
            0, 0, // halt
            MEM_SHARED_START,0,0,0, 0,0,0,0, 0,0,0,0,
            0,0,0,0, 0,0,0,0, 0,0,0,0, 0,0,0,0,
            // r8
            MEM_SHARED_START, MEM_SHARED_START,
            MEM_SHARED_START, MEM_SHARED_START,
            MEM_PRIV_NV_START+0x20, MEM_PRIV_NV_START+0x20,
            MEM_PRIV_NV_START+0x20, MEM_PRIV_NV_START+0x20,
        ];
        let to_code = &[
            0x0817, // Store [r0+], c0
            0x0917, // Store [r1+], c0
            0xf104, // move ri = c1
        ];
        let mut vm = vm_setup(to_write, to_code);
        let (vmm, proc) = vm_wait_run(&mut vm);
        assert!(proc.ins_ptr.x > MEM_SHARED_START);
        eprintln!("ins: {:x}", proc.ins_ptr.x);
        assert_eq!(
            (vmm[0x000].0, vmm[0x001].0, vmm[0x004].0, vmm[0x005].0),
            (to_write[0], to_write[1], to_write[0], to_write[1]) );
        let m = &proc.priv_mem;
        assert_eq!(m[0x20], to_write[0]);
        assert_eq!(m[0x21], to_write[1]);
        assert_eq!(m[0x24], to_write[0]);
        assert_eq!(m[0x25], to_write[1]);
        assert_eq!(proc.reg[0].x, to_write[0x20]+8);
        assert_eq!(proc.reg[0].y, to_write[0x21]);
        assert_eq!(proc.reg[0].z, to_write[0x22]);
        assert_eq!(proc.reg[0].w, to_write[0x23]);
        assert_eq!(proc.reg[1].x, to_write[0x24]+8);
        assert_eq!(proc.reg[1].y, to_write[0x25]);
        assert_eq!(proc.reg[1].z, to_write[0x26]);
        assert_eq!(proc.reg[1].w, to_write[0x27]);
    }
    #[test]
    fn ins_mem_scatter() {
        let to_write = &[
            // stored into shared:
            0x0a27, // Store *[r2], c0
            0x0b27, // Store *[r3], c0
            0, 0, // halt
            MEM_SHARED_START,0,0,0, 0,0,0,0, 0,0,0,0,
            0,0,0,0, 0,0,0,0, 0,0,0,0, 0,0,0,0,
            // r8
            MEM_SHARED_START+0x0, MEM_SHARED_START+0x1,
            MEM_SHARED_START+0x2, MEM_SHARED_START+0x3,
            MEM_PRIV_NV_START+0x20, MEM_PRIV_NV_START+0x21,
            MEM_PRIV_NV_START+0x22, MEM_PRIV_NV_START+0x23,
            MEM_SHARED_START+0x4, MEM_SHARED_START+0x5,
            MEM_SHARED_START+0x6, MEM_SHARED_START+0x7,
            MEM_PRIV_NV_START+0x24, MEM_PRIV_NV_START+0x25,
            MEM_PRIV_NV_START+0x26, MEM_PRIV_NV_START+0x27,
        ];
        let to_code = &[
            0x0827, // Store *[r0], c0
            0x0927, // Store *[r1], c0
            0xf104, // Move ri = c1
        ];
        let mut vm = vm_setup(to_write, to_code);
        let (vmm, proc) = vm_wait_run(&mut vm);
        assert!(proc.ins_ptr.x > MEM_SHARED_START);
        eprintln!("ins: {:x}", proc.ins_ptr.x);
        assert_eq!(
            (vmm[0x000].0, vmm[0x001].0, vmm[0x004].0, vmm[0x005].0),
            (to_write[0], to_write[1], to_write[0], to_write[1]) );
        let m = &proc.priv_mem;
        assert_eq!(m[0x20], to_write[0]);
        assert_eq!(m[0x21], to_write[1]);
        assert_eq!(m[0x24], to_write[0]);
        assert_eq!(m[0x25], to_write[1]);
        assert_eq!(proc.reg[0].x, to_write[0x20]);
        assert_eq!(proc.reg[0].y, to_write[0x21]);
        assert_eq!(proc.reg[0].z, to_write[0x22]);
        assert_eq!(proc.reg[0].w, to_write[0x23]);
        assert_eq!(proc.reg[1].x, to_write[0x24]);
        assert_eq!(proc.reg[1].y, to_write[0x25]);
        assert_eq!(proc.reg[1].z, to_write[0x26]);
        assert_eq!(proc.reg[1].w, to_write[0x27]);
    }
    #[test]
    fn ins_mem_scatter_inc() {
        let to_write = &[
            // stored into shared:
            0x0a37, // Store *[r2+], c0
            0x0b37, // Store *[r3+], c0
            0, 0, // halt
            MEM_SHARED_START,0,0,0, 0,0,0,0, 0,0,0,0,
            0,0,0,0, 0,0,0,0, 0,0,0,0, 0,0,0,0,
            // r8
            MEM_SHARED_START+0x0, MEM_SHARED_START+0x1,
            MEM_SHARED_START+0x2, MEM_SHARED_START+0x3,
            MEM_PRIV_NV_START+0x20, MEM_PRIV_NV_START+0x21,
            MEM_PRIV_NV_START+0x22, MEM_PRIV_NV_START+0x23,
            MEM_SHARED_START+0x4, MEM_SHARED_START+0x5,
            MEM_SHARED_START+0x6, MEM_SHARED_START+0x7,
            MEM_PRIV_NV_START+0x24, MEM_PRIV_NV_START+0x25,
            MEM_PRIV_NV_START+0x26, MEM_PRIV_NV_START+0x27,
        ];
        let to_code = &[
            0x0837, // Store *[r0+], c0
            0x0937, // Store *[r1+], c0
            0xf104, // Move ri = c1
        ];
        let mut vm = vm_setup(to_write, to_code);
        let (vmm, proc) = vm_wait_run(&mut vm);
        assert!(proc.ins_ptr.x > MEM_SHARED_START);
        eprintln!("ins: {:x}", proc.ins_ptr.x);
        assert_eq!(
            (vmm[0x000].0, vmm[0x001].0, vmm[0x004].0, vmm[0x005].0),
            (to_write[0], to_write[1], to_write[0], to_write[1]) );
        let m = &proc.priv_mem;
        assert_eq!(m[0x20], to_write[0]);
        assert_eq!(m[0x21], to_write[1]);
        assert_eq!(m[0x24], to_write[0]);
        assert_eq!(m[0x25], to_write[1]);
        assert_eq!(proc.reg[0].x, to_write[0x20]+1);
        assert_eq!(proc.reg[0].y, to_write[0x21]+1);
        assert_eq!(proc.reg[0].z, to_write[0x22]+1);
        assert_eq!(proc.reg[0].w, to_write[0x23]+1);
        assert_eq!(proc.reg[1].x, to_write[0x24]+1);
        assert_eq!(proc.reg[1].y, to_write[0x25]+1);
        assert_eq!(proc.reg[1].z, to_write[0x26]+1);
        assert_eq!(proc.reg[1].w, to_write[0x27]+1);
    }

    // TODO test for load inc seq 1 or gather inc seq 1 not incrementing any extra address words
    #[test]
    fn test_load_seq_inc() {
        let to_write = &[
            0
        ];
        let to_code = &[
            0x800c, // 0x40 SetOne R0
            0x900c, // 0x41 SetOne R1
            0xa00c, // 0x42 SetOne R2
            0xb00c, // 0x43 SetOne R3
            0x8fd6, // 0x44 LoadInc1 R0, Ri;
            0xeeee, // 0x45 [Data]
            0x0f16, // 0x46 Skip4 C0, Ri // Inc4 Ri
            0x80fc, // 0x47 SetAll R0
            0x80fc, // 0x48 SetAll R0
            0x80fc, // 0x49 SetAll R0
            0x80fc, // 0x4a SetAll R0
            0x9f96, // 0x4b LoadInc2 R1, Ri;
            0xeeee, // 0x4c [Data]
            0xeeee, // 0x4d [Data]
            0x0f16, // 0x4e Skip4 C0, Ri // Inc4 Ri
            0x90fc, // 0x4f SetAll R1
            0x90fc, // 0x50 SetAll R1
            0x90fc, // 0x51 SetAll R1
            0x90fc, // 0x52 SetAll R1
            0xaf56, // 0x53 LoadInc3 R2, Ri;
            0xeeee, // 0x54 [Data]
            0xeeee, // 0x55 [Data]
            0xeeee, // 0x56 [Data]
            0x0f16, // 0x57 Skip4 C0, Ri // Inc4 Ri
            0xa0fc, // 0x58 SetAll R1
            0xa0fc, // 0x59 SetAll R1
            0xa0fc, // 0x5a SetAll R1
            0xa0fc, // 0x5b SetAll R1
            0x0000, // 0x5c Halt
        ];
        let mut vm = vm_setup(to_write, to_code);
        let (_, proc) = vm_wait_run(&mut vm);
        assert!(proc.ins_ptr.x + 1 >= MEM_PRIV_NV_START + to_code.len() as u16);
        assert_eq!(proc.ins_ptr, VMRegister{ x: proc.ins_ptr.x, y:0, z:0, w:0 });
        assert_eq!(proc.reg[0], VMRegister{ x: 0xeeee, y:1, z:1, w:1 });
        assert_eq!(proc.reg[1], VMRegister{ x: 0xeeee, y:0xeeee, z:1, w:1 });
        assert_eq!(proc.reg[2], VMRegister{ x: 0xeeee, y:0xeeee, z:0xeeee, w:1 });
        assert_eq!(proc.reg[3], VMRegister{ x: 1, y:1, z:1, w:1 });
    }
    #[test]
    fn test_gather_seq_inc() {
        let to_write = &[
            /* 0x00 */ 0,0x8,0x10,0x14,
            /* 0x04 */ 0,0,0,0,
            // Ri.y    0:   1:
            /* 0x08 */ 0x10,0x11,0x12,0x13,
            /* 0x0c */ 0x20,0x21,0x22,0x23,
            /* 0x10 */ 0x30,0x31,0x32,0x33,
            /* 0x14 */ 0x40,0x41,0x42,0x43,
            /* 0x18 */ 0,0,0,0,
            /* 0x1c */ 0,0,0,0,
        ];
        let to_code = &[
            0xf014, // Move.yzw Ri, C0
            0x8ff6, // GatherInc1 R0, Ri; // no inc YZW
            0xe100, // [Data]
            0x9fb6, // GatherInc2 R1, Ri; // load Y=0x10
            0xe200, // [Data]
            0xaf76, // GatherInc3 R2, Ri; // load Y=0x11, Z=0x30
            0xe300, // [Data]
            0xbf36, // GatherInc4 R3, Ri; // load Y=0x12, Z=0x31, W=0x40
            0xe400, // [Data]             // Ri points at 0x13,0x32,0x41
            0x0000, // Halt
        ];
        let mut vm = vm_setup(to_write, to_code);
        let (_, proc) = vm_wait_run(&mut vm);
        assert!(proc.ins_ptr.x + 1 >= MEM_PRIV_NV_START + to_code.len() as u16);
        assert_eq!(proc.ins_ptr, VMRegister{
            x: proc.ins_ptr.x, // wherever PC ended up
            y:to_write[1]+3,
            z:to_write[2]+2,
            w:to_write[3]+1
        });
        assert_eq!(proc.reg[0], VMRegister{ x: 0xe100, y:0, z:0, w:0 });
        assert_eq!(proc.reg[1], VMRegister{ x: 0xe200, y:0x10, z:0, w:0 });
        assert_eq!(proc.reg[2], VMRegister{ x: 0xe300, y:0x11, z:0x30, w:0 });
        assert_eq!(proc.reg[3], VMRegister{ x: 0xe400, y:0x12, z:0x31, w:0x40 });
    }
    #[test]
    fn test_shr() {
        let to_write = &[
            0xffff, 0,0,0,
            0xff,0xff,0xff,0xff,
        ];
        let to_code = &[
            0x8004, // Move.xyzw R0, C0
            0x810A, // shift
            0x8004, // Move.xyzw R0, C0
            0x811A, // shift
            0x8004, // Move.xyzw R0, C0
            0x812A, // shift
            0x8004, // Move.xyzw R0, C0
            0x813A, // rotate
            0x8004, // Move.xyzw R0, C0
            0x810b, // shift
            0x8004, // Move.xyzw R0, C0
            0x811b, // shift
            0x8004, // Move.xyzw R0, C0
            0x812b, // shift
            0x8004, // Move.xyzw R0, C0
            0x813b, // rotate
                    // use litterals
            0x8004, // Move.xyzw R0, C0
            0x8f8A, // shift
            0x8004, // Move.xyzw R0, C0
            0x8f9A, // shift
            0x8004, // Move.xyzw R0, C0
            0x8faA, // shift
            0x8004, // Move.xyzw R0, C0
            0x8fbA, // rotate
            0x8004, // Move.xyzw R0, C0
            0x8f8b, // shift
            0x8004, // Move.xyzw R0, C0
            0x8f9b, // shift
            0x8004, // Move.xyzw R0, C0
            0x8fab, // shift
            0x8004, // Move.xyzw R0, C0
            0x8fbb, // rotate
        ];
        let mut vm = vm_setup(to_write, to_code);
        let (_, _) = vm_wait_run(&mut vm);
    }
    #[test]
    fn test_nav_module_fixed_target() {
        let to_write = &[ 0 ];
        let to_code = &[ 0 ];
        let mut vm = vm_setup(to_write, to_code);
        vm.tick(0);
        let (user, phy, _) = vm.get_user_and_ship_mut(0).unwrap();
        phy.pos = Point2::new(90.0f32, 90.0f32);
        phy.vel = Point2::default();
        phy.spin = 0.0;
        phy.heading = 0.0;
        user.nav.target_select = 0;
        //user.nav.target_screen_x = 130;
        //user.nav.target_screen_y = 50;
        user.nav.target_screen_x = 90 ;//+ 40;
        user.nav.target_screen_y = 90 - 40;
        let points = [
            (0, -40), (40, -40), (40, 0), (40i16, 40i16),
            (0, 40), (-40, 40), (-40, 0), (-40, -40)
        ];
        let headings = [0.0, 0.125, 0.250, 0.375, 0.500, 0.625, 0.750, 0.875, ];
        let exp_rel_heading_to = [
            0x0000, 0x7000, 0x6000, 0x5000,
            0x4000, 0x3000, 0x2000, 0x1000];
        let exp_rel_heading_fro = [
            0x4000, 0x3000, 0x2000, 0x1000,
            0x0000, 0x7000, 0x6000, 0x5000];
        let exp_abs_heading_to = [
            0x0000, 0x1000, 0x2000, 0x3000,
            0x4000, 0x5000, 0x6000, 0x7000];
        let exp_abs_heading_fro = [
            0x4000, 0x5000, 0x6000, 0x7000,
            0x0000, 0x1000, 0x2000, 0x3000];
        let mut rel_heading_to = [0; 8];
        let mut rel_heading_fro = [0; 8];
        let mut abs_heading_to = [0; 8];
        let mut compass = [0; 8];
        let mut abs_heading_fro = [0; 8];
        let mut rel_points = [(0,0); 8];
        for (index, &heading) in headings.iter().enumerate() {
            let (_, phy, _) = vm.get_user_and_ship_mut(0).unwrap();
            phy.heading = heading;
            vm_wait_run(&mut vm);
            let user = vm.make_user(0);
            rel_heading_to[index] =
                user.nav.target_rel_heading_to as i16;
            rel_heading_fro[index] =
                user.nav.target_rel_heading_fro as i16;
            rel_points[index] = (
                user.nav.target_rel_dist_x as i16,
                user.nav.target_rel_dist_y as i16);
            compass[index] = user.flight.current_compass as i16;
        }
        for (index, &(point_x, point_y)) in points.iter().enumerate() {
            let (user, phy, _) = vm.get_user_and_ship_mut(0).unwrap();
            phy.heading = 0.25;
            user.nav.target_screen_x = (90 + point_x) as u16;
            user.nav.target_screen_y = (90 + point_y) as u16;
            vm_wait_run(&mut vm);
            let (user, _, _) = vm.get_user_and_ship_mut(0).unwrap();
            abs_heading_to[index] =
                user.nav.target_abs_heading_to as i16;
            abs_heading_fro[index] =
                user.nav.target_abs_heading_fro as i16;
        }
        let (user, _, _) = vm.get_user_and_ship_mut(0).unwrap();
        assert_eq!(user.nav.current_ship_x, 90);
        assert_eq!(user.nav.current_ship_y, 90);
        assert_eq!(rel_heading_to, exp_rel_heading_to, "{:04x?}", rel_heading_to);
        assert_eq!(rel_heading_fro, exp_rel_heading_fro, "{:04x?}", rel_heading_fro);
        assert_eq!(abs_heading_to, exp_abs_heading_to, "{:04x?}", abs_heading_to);
        assert_eq!(compass, exp_abs_heading_to, "{:04x?}", abs_heading_to);
        assert_eq!(abs_heading_fro, exp_abs_heading_fro, "{:04x?}", abs_heading_fro);
    }

    struct TestVM {
        expectations: Vec<Option<u16>>,
    }
    impl VMAccessPriv for TestVM {
        fn read_priv(&self, _: u8, _: u16) -> u16 { 0 }
        fn write_priv(&mut self, _: u8, addr: u16, value: u16) {
            let expect_value = self.expectations.get(addr as usize).unwrap_or(&None);
            assert_eq!((addr, expect_value), (addr, &Some(value)));
        }
    }

    fn test_write_run(test_string: &str, exp: Vec<Option<u16>>) {
        let mut vm = TestVM{expectations: exp};
        let mut split = test_string.split_whitespace();
        vm_write(&mut split, &mut vm, 0, 0);
    }
    #[test]
    fn test_write_simple() {
        let beef = vec![ Some(0xdead), Some(0xbeef), ];
        test_write_run("deadbeef! ", beef.clone());
        test_write_run("dead beef! ", beef.clone());
        test_write_run("dead beef ! ", beef.clone());
        test_write_run("deadbeef!", beef.clone());
        test_write_run("deadbeef !", beef.clone());
        test_write_run("ᚺᚾ ᛁᛃ ᛈᛇ ᛉᛊ ᛏᛒ ᛖᛗ ᛚᛜ ᛞᛟ",
            vec![ Some(0x0123), Some(0x4567), Some(0x89ab), Some(0xcdef), ]);
    }
    #[test]
    fn test_write_runic_basic() {
        test_write_run("ᛖ×ᚨᛒᚱᛁᚢᛞᚲ!",
            vec![
            Some(0x000a), None,
            Some(0x000a), Some(0x000a), Some(0x000a),
            Some(0x000a), Some(0x000a), Some(0x000a),
            Some(0x000a), Some(0x000a), Some(0x000a),
            None, None, Some(0xe000),
        ]);
    }
    #[test]
    fn test_write_runic_skips() {
        // skip forward in the address space
        // by N
        test_write_run("12341ᚢ4531",
            vec![ Some(0x1234), None, Some(0x4531) ]);
        // skip forward a word without writting
        // and without affecting input
        test_write_run("123456ᚨ78",
            vec![ Some(0x1234), None, Some(0x5678) ]);
    }
    #[test]
    fn test_write_runic_fills() {
        // write 0 words, N times
        test_write_run("4ᚠ", vec![Some(0), Some(0), Some(0), Some(0)]);
        test_write_run("12ᚠ", vec![
            Some(0), Some(0), Some(0), Some(0),
            Some(0), Some(0), Some(0), Some(0),
            Some(0), Some(0), Some(0), Some(0),
            Some(0), Some(0), Some(0), Some(0),
            Some(0), Some(0),
        ]);
        test_write_run("4ᚠ1234", vec![Some(0), Some(0), Some(0), Some(0), Some(0x1234)]);
        // repeat the "last written" value {1}N times
        test_write_run("12345ᚱ", vec![
            Some(0x1234), Some(0x1234), Some(0x1234),
            Some(0x1234), Some(0x1234), Some(0x1234),
        ]);
        // repeat the "last written" value 1 times
        test_write_run("1234ᚱ", vec![
            Some(0x1234), Some(0x1234),
        ]);
        // the ᚠ rune does not affect "last written"
        test_write_run("12344ᚠ2ᚱ", vec![
            Some(0x1234), // inital sets "last"
            Some(0), Some(0), Some(0), Some(0), // fill zero
            Some(0x1234), Some(0x1234), // repeat 2 of "last"
        ]);
    }
    #[test]
    fn the_rem_operator_is_really_evil() {
        assert!(evil_point_wrapping_diff_function(
                Point2::new(10.0, 10.0), Point2::new(1900.0, 1000.0)).length()
            < evil_point_wrapping_diff_function(
                Point2::new(10.0, 10.0), Point2::new(1000.0, 500.0)).length());
        assert!(
            evil_point_wrapping_diff_function(Point2::new(1900.0, 1000.0), Point2::new(10.0, 10.0)).length()
            < evil_point_wrapping_diff_function(Point2::new(1000.0, 500.0), Point2::new(10.0, 10.0)).length());
    }
    #[test]
    fn test_write_runic_short_l() {
        // left align and write current value
        test_write_run("12ᚲ3400", vec![Some(0x1200), Some(0x3400)]);
        // left align and write current value
        test_write_run("1ᚲ3400", vec![Some(0x1000), Some(0x3400)]);
        // left align and write current value
        test_write_run("125ᚲ3400", vec![Some(0x1250), Some(0x3400)]);
    }
    #[test]
    fn test_write_runic_short_r() {
        // right align and write current value
        test_write_run("12×3400", vec![Some(0x0012), Some(0x3400)]);
        // right align and write current value
        test_write_run("1×3400", vec![Some(0x0001), Some(0x3400)]);
        // right align and write current value
        test_write_run("125×3400", vec![Some(0x0125), Some(0x3400)]);
    }

    fn reflective_persist_test(state: &SimulationVM) {
        let the_data =
            write_persist(state)
            .expect("serialization without errors");
        let persistified_data =
            PersistValue::load_from_buffer(&the_data)
            .expect("persist value should always be valid");
        eprintln!("Val: {persistified_data:#x?}");
        let mut reflected: SimulationVM =
            SimulationVM::load_from_persist(persistified_data)
            .expect("deserialization without errors");
        //let partial: serde_json::Value = read_persist(the_data.as_slice()).expect("partial deserialize");
        //let mut reflected_partial: SimulationVM = serde_json::from_value(partial).expect("deserialization without errors");
        reflected.memory_invalidate();
        compare_sim_states(state, &reflected);
        use std::fs::{read as read_file, write as write_file};
        let the_test_file = "test_previous_state.state";
        match read_file(the_test_file) {
            Ok(file_data) => {
                let raw_value =
                    PersistValue::load_from_buffer(&file_data)
                    .expect("persist value should always be valid");
                eprintln!("Val: {raw_value:#x?}");
                let mut previous: SimulationVM =
                    SimulationVM::load_from_persist(raw_value)
                    .expect("version continutity");
                previous.memory_invalidate();
                compare_sim_states(state, &previous);
            }
            Err(_) => {
                if let Err(e) = write_file(the_test_file, the_data) {
                    panic!("failed to write test data {e}");
                }
            }
        }
    }

    fn compare_sim_states(a: &SimulationVM, b: &SimulationVM) {
        for (k, lhs) in a.users.iter() {
            let rhs = b.users.get(k)
                .expect("user must exist after deserialization");
            let WaveProc {
                cval,
                reg,
                ins_ptr,
                priv_mem,
                sleep_for,
                lval,
                rval,
                defer,
                core_id,
                current_ins_addr,
                is_running,
                save_ri,
                save_except,
                bank1_select,
                protect,
                mod_selects,
                con_store
            } = lhs.proc.as_ref();
            let rproc = rhs.proc.as_ref();
            assert_eq!(cval,             &rproc.cval);
            assert_eq!(reg,              &rproc.reg);
            assert_eq!(ins_ptr,          &rproc.ins_ptr);
            assert_eq!(priv_mem,         &rproc.priv_mem);
            assert_eq!(sleep_for,        &rproc.sleep_for);
            assert_eq!(lval,             &rproc.lval);
            assert_eq!(rval,             &rproc.rval);
            assert_eq!(defer,            &rproc.defer);
            assert_eq!(core_id,          &rproc.core_id);
            assert_eq!(current_ins_addr, &rproc.current_ins_addr);
            assert_eq!(is_running,       &rproc.is_running);
            assert_eq!(save_ri,          &rproc.save_ri);
            assert_eq!(save_except,      &rproc.save_except);
            assert_eq!(bank1_select,     &rproc.bank1_select);
            assert_eq!(protect,          &rproc.protect);
            assert_eq!(mod_selects,      &rproc.mod_selects);
            assert_eq!(con_store,        &rproc.con_store);
            assert_eq!(&lhs.agent, &rhs.agent);
            assert_eq!(lhs.ship_index.is_some(), rhs.ship_index.is_some(), "ship exists");
            if let (Some(lhs_index), Some(rhs_index)) = (lhs.ship_index.as_ref(), rhs.ship_index.as_ref()) {
                let (lhs_eid, lhs_phy) = &a.physics_entities[*lhs_index];
                let (lhs_ent_eid, lhs_ent) = &a.display_entities[*lhs_index];
                let (rhs_eid, rhs_phy) = &b.physics_entities[*rhs_index];
                let (rhs_ent_eid, rhs_ent) = &b.display_entities[*rhs_index];
                assert_ne!(lhs.eid, 0);
                assert_eq!(lhs.eid, *lhs_eid);
                assert_eq!(lhs.eid, *lhs_ent_eid);
                assert_ne!(rhs.eid, 0);
                assert_eq!(rhs.eid, *rhs_eid);
                assert_eq!(rhs.eid, *rhs_ent_eid);
                assert_eq!(lhs.eid, rhs.eid);
            }
            assert_eq!(&lhs.nav, &rhs.nav);
            assert_eq!(&lhs.flight, &rhs.flight);
            assert_eq!(&lhs.user_login, &rhs.user_login);
            assert_eq!(&lhs.user_name, &rhs.user_name);
            assert_eq!(&lhs.user_color, &rhs.user_color);
            assert_eq!(&lhs.user_color_loaded, &rhs.user_color_loaded);
        }
        assert_eq!(&a.memory, &b.memory);
    }

    #[test]
    fn persist_vm() {
        let mut users = HashMap::new();
        let test_uid = 9230529035839;
        let mut test_user = Box::new(VMUser{
            eid: 1,
            proc: Box::new(WaveProc {
                cval: [VMRegister{x:342, y: 92, z: 1000, w: 32905}; 8],
                reg: [VMRegister{x:2, y: 1, z: 3, w: 6}; 7],
                lval: VMRegister{x:342, y: 92, z: 1000, w: 32905},
                rval: VMRegister{x:493, y: 0, z: 0, w: 0x8000},
                ins_ptr: VMRegister{x: 1010, y: 230, z: 2333, w: 0xffff},
                sleep_for: 22,
                defer: Some(DeferredOp::DelayLoad(0x32, RegIndex::R4)),
                priv_mem: [0; MEM_PRIV_NV_SIZE],
                is_running: true,
                bank1_select: 1,
                current_ins_addr: 0,
                save_except: VMRegister{x:343, y: 93, z: 1002, w: 32906},
                save_ri: VMRegister{x: 1015, y: 235, z: 2338, w: 0xe3bc},
                core_id: 1,
                con_store: VMConsts::default(),
                mod_selects: default_module_selects(),
                protect: VMProtections {
                    core_control: true,
                    reg_saves: true,
                    exec_sleep: true,
                    exec_halt_inval: true,
                    in_pma: false,
                    in_shared: false,
                    in_nta: false,
                    pma_from_nta: MemoryProtect::ReadOnly,
                    pma_from_sma: MemoryProtect::AccessException,
                    nta_from_sma: MemoryProtect::AccessException,
                },
            }),
            agent: Box::new(WaveProc {
                cval: [VMRegister{x:342, y: 92, z: 1000, w: 32905}; 8],
                reg: [VMRegister{x:2, y: 1, z: 3, w: 6}; 7],
                lval: VMRegister{x:342, y: 92, z: 1000, w: 32905},
                rval: VMRegister{x:493, y: 0, z: 0, w: 0x8000},
                ins_ptr: VMRegister{x: 1010, y: 230, z: 2333, w: 0xffff},
                sleep_for: 22,
                defer: Some(DeferredOp::DelayLoad(0x32, RegIndex::R4)),
                priv_mem: [0; MEM_PRIV_NV_SIZE],
                is_running: true,
                bank1_select: 1,
                current_ins_addr: 0,
                save_except: VMRegister{x:344, y: 94, z: 1003, w: 32907},
                save_ri: VMRegister{x: 1016, y: 236, z: 2339, w: 0xe3bd},
                core_id: 2,
                con_store: VMConsts::default(),
                mod_selects: default_module_selects(),
                protect: VMProtections {
                    core_control: true,
                    reg_saves: true,
                    exec_sleep: true,
                    exec_halt_inval: true,
                    in_pma: false,
                    in_shared: false,
                    in_nta: false,
                    pma_from_nta: MemoryProtect::ReadOnly,
                    pma_from_sma: MemoryProtect::AccessException,
                    nta_from_sma: MemoryProtect::AccessException,
                },
            }),
            flight: FlightModule {
                req_vel_x: 8,
                req_vel_y: 3,
                req_vel_z: 9,
                save_7: 2356,
                req_heading: 8234,
                save_d: 2,
                save_e: 3,
                save_f: 2,
                engine: 31,
                save_15: 15,
                save_16: 16,
                save_17: 17,
                color: 23443,
                color_mix: 1,
                ..Default::default()
            },
            nav: NavModule {
                target_screen_x: 123,
                target_screen_y: 345,
                target_screen_z: 325,
                target_screen_w: 234,
                target_select: 288,
                target_id_1: 92,
                target_id_2: 394,
                target_id_3: 233,
                ..Default::default()
            },
            rad: RadModule {
                scan_mem: 49,
                ..Default::default()
            },
            user_color_loaded: true,
            user_color: 0xcccccc,
            user_name: String::from("Test"),
            user_login: String::from("test"),
            ..Default::default()
        });
        let mut sample_block = MemoryBlock {
            mem: [0; _]
        };
        for (index, word) in sample_block.mem.iter_mut().enumerate() {
            *word = (index & 511) as u16 + 1;
        }
        test_user.mem_blocks.push(sample_block);
        users.insert(test_uid, test_user);
        let mut state = SimulationVM {
            users, processes: VecDeque::new(),
            collision_events: VecDeque::new(),
            physics_entities: Vec::new(),
            display_entities: Vec::new(),
            memory: [(4, 4); MEM_SHARED_SIZE_U]
        };
        for uid in [9230529035839] {
            let eid = state.users.get_mut(&uid).unwrap().eid;
            let (ship_index, eid, phy, _) =
                state.instance_ship();
            phy.randomize_position();
            state.display_entities[ship_index].0 = 1;
            state.physics_entities[ship_index].0 = 1;
            state.users.get_mut(&uid).unwrap()
                .ship_index = Some(ship_index);
        }
        state.memory_invalidate();
        reflective_persist_test(&state);
    }
}

