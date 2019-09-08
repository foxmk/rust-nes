use minifb;
use rand;
use std::time;

const WIDTH: usize = 640;
const HEIGHT: usize = 480;

const BLACK: u32 = 0x0;

fn main() -> Result<(), minifb::Error> {
    let mut noise;
    let mut carry;
    let mut seed = 0xbeefu32;

    let mut window = minifb::Window::new("NES emulator", WIDTH, HEIGHT, minifb::WindowOptions::default())?;

    let mut buf: Vec<u32> = Vec::with_capacity(WIDTH * HEIGHT);
    buf.resize(WIDTH * HEIGHT, BLACK);

    let mut running = true;

    while running {
        let now = time::Instant::now();

        for p in buf.iter_mut() {
//            *p = rand::random::<u32>()
            noise = seed;
            noise >>= 3;
            noise ^= seed;
            carry = noise & 1;
            noise >>= 1;
            seed >>= 1;
            seed |= carry << 30;
            noise &= 0xFF;
            *p = (noise << 16) | (noise << 8) | noise;
        }

        if window.is_key_pressed(minifb::Key::Escape, minifb::KeyRepeat::No) {
            running = false;
        }

        window.update_with_buffer(&buf)?;

        let elapsed = time::Instant::now().duration_since(now);

        let fps = 1000000.0 / elapsed.as_micros() as f32;

        window.set_title(format!("NES emulator. FPS: {}", fps).as_str())
    }

    Ok(())
}
