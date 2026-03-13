struct Inspector<'a>(&'a u8);

impl<'a> Drop for Inspector<'a> {
    fn drop(&mut self) {}
}

fn main() {
    let mut inspector = None;
    let days = Box::new(1);
    inspector = Some(Inspector(&days));
    println!("Findol");
}
