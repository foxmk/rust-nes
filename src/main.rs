use std::collections::HashMap;
use std::convert::From;
use std::error;
use std::fmt;
use std::fs::File;
use std::io::BufReader;
use std::time;
use std::borrow::Borrow;
use image;
use minifb;

const WIDTH: usize = 640;
const HEIGHT: usize = 480;

const BLUE: u32 = 0xFF000088;

#[derive(Debug)]
enum NesEmuError {
    SpriteLoadingError(String),
    Other(String),
}

impl fmt::Display for NesEmuError {
    fn fmt(&self, f: &mut fmt::Formatter) -> Result<(), fmt::Error> {
        unimplemented!()
    }
}

impl error::Error for NesEmuError {
    fn source(&self) -> Option<&(dyn error::Error + 'static)> {
        match *self {
            NesEmuError::Other(_) => None,
            NesEmuError::SpriteLoadingError(_) => None,
        }
    }
}

impl From<std::io::Error> for NesEmuError {
    fn from(inner: std::io::Error) -> Self {
        NesEmuError::SpriteLoadingError(inner.to_string())
    }
}

impl From<image::ImageError> for NesEmuError {
    fn from(inner: image::ImageError) -> Self {
        NesEmuError::SpriteLoadingError(inner.to_string())
    }
}

impl From<minifb::Error> for NesEmuError {
    fn from(inner: minifb::Error) -> Self {
        NesEmuError::Other(inner.to_string())
    }
}

fn draw_sprite(buffer: &mut [u32], sprite: &[u32; 64], x: usize, y: usize, pixel_size: usize) {
    for (i, p) in sprite.iter().enumerate() {
        let sprite_x = i % 8;
        let sprite_y = i / 8;

        for px in 0..pixel_size {
            for py in 0..pixel_size {
                let screen_x = (x + sprite_x) * pixel_size + px;
                let screen_y = (y + sprite_y) * pixel_size + py;

                buffer[screen_x + WIDTH * screen_y] = p.clone();
            }
        }
    }
}

fn draw_string(buffer: &mut [u32], pixel_size: usize, x: usize, y: usize, s: &str, glyphs: &Glyphs) {
    for (i, c) in s.chars().enumerate() {
        draw_sprite(buffer, &glyphs.get(c as char), x + i * 8, y, pixel_size);
    }
}

struct Glyphs {
    glyphs: HashMap<char, [u32; 64]>,
}

impl Glyphs {
    pub fn new() -> Self {
        let file = File::open("font.png").unwrap();
        let buf_reader = BufReader::new(file);
        let font_image = image::load(buf_reader, image::ImageFormat::PNG).unwrap();

        let mut sprites: HashMap<char, [u32; 64]> = HashMap::new();

        let img = font_image.to_rgba();
        for c in 0..=0xFF as u8 {
            let sprite_x = (c % 16) as u32;
            let sprite_y = (c / 16) as u32;
            let sprite_start_x = sprite_x * 8 + sprite_x * 2 + 1; // Fringe
            let sprite_start_y = sprite_y * 8 + sprite_y * 2 + 1;

            let mut buf = [0; 64];
            for y in 0..8 {
                for x in 0..8 {
                    let img_x = sprite_start_x + x;
                    let img_y = sprite_start_y + y;
                    let px = img.get_pixel(img_x, img_y).0;

                    if px[0] == 0x00 {
                        buf[x as usize + 8 * y as usize] = 0x00_00_00_00
                    } else {
                        buf[x as usize + 8 * y as usize] = 0xFF_FF_FF_FF
                    }
                }
            }

            sprites.insert(c as char, buf);
        }

        Self {
            glyphs: sprites,
        }
    }

    pub fn get(&self, c: char) -> [u32; 64] {
        *self.glyphs.get(&c).unwrap()
    }
}

fn main() -> Result<(), NesEmuError> {
    let glyphs = Glyphs::new();
    let mut window = minifb::Window::new("NES emulator", WIDTH, HEIGHT, minifb::WindowOptions::default())?;

    let mut buf: Vec<u32> = Vec::with_capacity(WIDTH * HEIGHT);
    buf.resize(WIDTH * HEIGHT, BLUE);

    let mut running = true;
    let mut fps: f32 = 0.0;
    let mut show_dbg = false;

    while running {
        let now = time::Instant::now();

        if window.is_key_pressed(minifb::Key::Escape, minifb::KeyRepeat::No) {
            running = false;
        }

        if window.is_key_pressed(minifb::Key::F10, minifb::KeyRepeat::No) {
            show_dbg = !show_dbg;
        }

        if show_dbg {
            draw_string(&mut buf, 1, 8, 8, format!("FPS: {}", fps).as_str(), &glyphs);
        }

        window.update_with_buffer(&buf)?;

        let elapsed = time::Instant::now().duration_since(now);
        fps = 1000000.0 / elapsed.as_micros() as f32;

        window.set_title(format!("NES emulator. FPS: {}", fps).as_str())
    }

    Ok(())
}
