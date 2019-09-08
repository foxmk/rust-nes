use minifb;
use rand;

fn main() -> Result<(), minifb::Error> {
    let mut window = minifb::Window::new("NES emulator", 640, 480, minifb::WindowOptions::default())?;

    let mut running = true;
    while running {
        let mut buf: Vec<u32> = Vec::new();
        buf.resize_with(640 * 480, || { rand::random::<u32>() });

        window.update_with_buffer(&buf)?;

        if window.is_key_pressed(minifb::Key::Escape, minifb::KeyRepeat::No) {
            running = false;
        }
    }

    Ok(())
}
