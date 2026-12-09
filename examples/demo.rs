fn main() {
    match json_rs::parse("{\"hello\": \"world\"}") {
        Ok(v) => {
            println!("{}", v);
        }
        Err(err) => {
            eprintln!("Error: could not parse JSON value: {:?}", err);
        }
    }
}
