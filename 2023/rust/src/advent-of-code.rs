use std::fmt::Display;
use std::fs::File;
use std::io;
use std::io::{BufRead, BufReader};

pub fn read_file_lines(path: &str) -> io::Result<io::Lines<BufReader<File>>> {
    let file = File::open(path).unwrap();
    let reader = BufReader::new(file);
    Ok(reader.lines())
}

pub fn print_equality_test<T>(expected: T, actual: T)
    where T: PartialEq + Display
{
    println!("Expected: {expected}, Actual: {actual}, Equal: {}", expected == actual)
}

