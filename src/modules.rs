
use core::fmt::Display;
use serde::{
    Deserialize, Serialize
};
use crate::Cycle;

pub trait ModuleBank {
    fn read_bank(&mut self, ctx: &mut Cycle, offset: u8) -> u16;
    fn write_bank(&mut self, ctx: &mut Cycle, offset: u8, value: u16);
}

#[derive(Debug, Default, Serialize, Deserialize, PartialEq)]
pub struct VMConsts {
    pub mem: [u16; 8*4],
}
impl ModuleBank for VMConsts {
    fn read_bank(&mut self, _: &mut Cycle, offset: u8) -> u16 {
        self.mem.get(offset as usize).map_or(0, |&v| v)
    }

    fn write_bank(&mut self, _: &mut Cycle, offset: u8, value: u16) {
        if let Some(slot) = self.mem.get_mut(offset as usize) {
            *slot = value;
        }
    }
}

#[derive(Debug, Default, Serialize, Deserialize, PartialEq)]
#[serde(default)]
pub struct FlightModule {
    pub req_vel_x: u16,
    pub req_vel_y: u16,
    pub req_vel_z: u16,
    pub save_7: u16,
    #[serde(skip)]
    pub current_vel_x: u16,
    #[serde(skip)]
    pub current_vel_y: u16,
    pub req_heading: u16,
    pub save_d: u16,
    pub save_e: u16,
    pub save_f: u16,
    #[serde(skip)]
    pub current_compass: u16,
    pub engine: u16,
    pub save_15: u16,
    pub save_16: u16,
    pub save_17: u16,
    pub color: u16,
    pub color_mix: u16, // TODO
}
impl Display for FlightModule {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "RRV[{:4x}, {:4x}] RH[{:4x}] CRV[{:4x} {:4x}] E:Y{}{},X{}{},H{}{}",
            self.req_vel_x, self.req_vel_y, self.req_heading,
            self.current_vel_x,
            self.current_vel_y,
            if (self.engine & 1) != 0 {'+'} else {' '},
            if (self.engine & 2) != 0 {'-'} else {' '},
            if (self.engine & 4) != 0 {'+'} else {' '},
            if (self.engine & 8) != 0 {'-'} else {' '},
            if (self.engine & 16) != 0 {'E'} else {'D'},
            if (self.engine & 32) != 0 {'A'} else {'R'},
            )
    }
}
impl ModuleBank for FlightModule {
    fn read_bank(&mut self, _: &mut Cycle, offset: u8) -> u16 {
        match offset {
            0 => 1, 1 => 0x4000,
            0x4 => self.req_vel_x,
            0x5 => self.req_vel_y,
            0x6 => self.req_vel_z,
            0x7 => self.save_7,
            0x8 => self.current_vel_x,
            0x9 => self.current_vel_y,
            0xc => self.req_heading,
            0xd => self.save_d,
            0xe => self.save_e,
            0xf => self.save_f,
            0x10 => self.current_compass,
            0x14 => self.engine,
            0x15 => self.save_15,
            0x16 => self.save_16,
            0x17 => self.save_17,
            0x1c => self.color,
            0x1d => self.color_mix,
            _ => 0
        }
    }
    fn write_bank(&mut self, _: &mut Cycle, offset: u8, value: u16) {
        match offset {
            0x04 => { self.req_vel_x = value; },
            0x05 => { self.req_vel_y = value; },
            0x06 => { self.req_vel_z = value; },
            0x07 => { self.save_7 = value; },
            0x0c => { self.req_heading = value; },
            0x0d => { self.save_d = value; },
            0x0e => { self.save_e = value; },
            0x0f => { self.save_f = value; },
            0x14 => { self.engine = value; },
            0x15 => { self.save_15 = value; },
            0x16 => { self.save_16 = value; },
            0x17 => { self.save_17 = value; },
            0x1c => { self.color = value; },
            0x1d => { self.color_mix = value; },
            _ => {}
        }
    }
}

#[derive(Debug, Default, Serialize, Deserialize, PartialEq)]
#[serde(default)]
pub struct NavModule {
    #[serde(skip)]
    pub current_ship_x: u16,
    #[serde(skip)]
    pub current_ship_y: u16,
    pub target_screen_x: u16,
    pub target_screen_y: u16,
    pub target_screen_z: u16, // just storage
    pub target_screen_w: u16, // just storage
    pub target_select: u16, // done: [0] TODO: [1 2 N>2]
    pub target_id_1: u16, // TODO
    pub target_id_2: u16, // TODO
    pub target_id_3: u16, // TODO
    #[serde(skip)]
    pub target_rel_dist_x: u16,
    #[serde(skip)]
    pub target_rel_dist_y: u16,
    #[serde(skip)]
    pub target_rel_vel_x: u16, // TODO
    #[serde(skip)]
    pub target_rel_vel_y: u16, // TODO
    #[serde(skip)]
    pub target_abs_heading_to: u16,
    #[serde(skip)]
    pub target_abs_heading_fro: u16,
    #[serde(skip)]
    pub target_rel_heading_to: u16,
    #[serde(skip)]
    pub target_rel_heading_fro: u16,
}
impl Display for NavModule {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "<TODO NAV>")
    }
}
impl ModuleBank for NavModule {
    fn read_bank(&mut self, _: &mut Cycle, offset: u8) -> u16 {
        match offset {
            0 => 1, 1 => 0x4050,
            0x4 => self.current_ship_x,
            0x5 => self.current_ship_y,
            0x8 => self.target_screen_x,
            0x9 => self.target_screen_y,
            0xa => self.target_screen_z,
            0xb => self.target_screen_w,
            0xc => self.target_select,
            0xd => self.target_id_1,
            0xe => self.target_id_2,
            0xf => self.target_id_3,
            0x10 => self.target_rel_dist_x,
            0x11 => self.target_rel_dist_y,
            0x14 => self.target_rel_vel_x,
            0x15 => self.target_rel_vel_y,
            0x18 => self.target_abs_heading_to,
            0x1a => self.target_abs_heading_fro,
            0x1c => self.target_rel_heading_to,
            0x1e => self.target_rel_heading_fro,
            _ => 0
        }
    }
    fn write_bank(&mut self, _: &mut Cycle, offset: u8, value: u16) {
        match offset {
            0x08 => { self.target_screen_x = value; },
            0x09 => { self.target_screen_y = value; },
            0x0a => { self.target_screen_z = value; },
            0x0b => { self.target_screen_w = value; },
            _ => {}
        }
    }
}

#[derive(Debug, Default, Serialize, Deserialize, PartialEq)]
#[serde(default)]
pub struct RadModule {
    pub scan_mem: u16,
    #[serde(skip)]
    pub number_scan_returns: u16,
    #[serde(skip)]
    pub scans: [(u16, u16, u32); 6],
}
impl Display for RadModule {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "<TODO RAD>")
    }
}
impl ModuleBank for RadModule {
    fn read_bank(&mut self, _: &mut Cycle, offset: u8) -> u16 {
        match offset {
            0 => 1, 1 => 0x4040,
            0x7 => self.number_scan_returns,
            0x8 => self.scans[0].0,
            0x9 => self.scans[0].1,
            0xa => self.scans[0].2 as u16,
            0xb => (self.scans[0].2 >> 16) as u16,

            0xc => self.scans[1].0,
            0xd => self.scans[1].1,
            0xe => self.scans[1].2 as u16,
            0xf => (self.scans[1].2 >> 16) as u16,

            0x10 => self.scans[2].0,
            0x11 => self.scans[2].1,
            0x12 => self.scans[2].2 as u16,
            0x13 => (self.scans[2].2 >> 16) as u16,

            0x14 => self.scans[3].0,
            0x15 => self.scans[3].1,
            0x16 => self.scans[3].2 as u16,
            0x17 => (self.scans[3].2 >> 16) as u16,

            0x18 => self.scans[4].0,
            0x19 => self.scans[4].1,
            0x1a => self.scans[4].2 as u16,
            0x1b => (self.scans[4].2 >> 16) as u16,

            0x1c => self.scans[5].0,
            0x1d => self.scans[5].1,
            0x1e => self.scans[5].2 as u16,
            0x1f => (self.scans[5].2 >> 16) as u16,
            _ => 0
        }
    }
    fn write_bank(&mut self, _: &mut Cycle, offset: u8, value: u16) {
        match offset {
            _ => {}
        }
    }
}

