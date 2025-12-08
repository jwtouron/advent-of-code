use std::io::{ self, BufRead, BufReader, Read };
use std::iter::Iterator;
use std::str::{ FromStr };
use std::vec::{ Vec };
use std::fmt::{ Display };

#[derive(Debug)]
enum Rotation {
    Right(i32),
    Left(i32),
}

impl Rotation {
    fn amount(&self) -> i32 {
        match self {
            Self::Right(x) => *x,
            Self::Left(x) => *x,
        }
    }
}

impl FromStr for Rotation {
    type Err = String;
    fn from_str(s: &str) -> Result<Self, Self::Err> {
        if s.chars().nth(0) == Some('R') {
            return Ok(Rotation::Right(s[1..].parse::<i32>().unwrap()))
        } else if s.chars().nth(0) == Some('L') {
            return Ok(Rotation::Left(s[1..].parse::<i32>().unwrap()))
        } else {
            return Err(format!("Bad parse: {s}"))
        }
    }
}

fn main() {
    let mut rotations = Vec::with_capacity(100);

    let r = LineReader::new(io::stdin().lock());
    for line in r {
        let line = line.unwrap();
        rotations.push(Rotation::from_str(line.as_str()).unwrap());
    }

    part1(&rotations);
    part2(&rotations);
}

fn part1(rotations: &Vec<Rotation>) {
    use Rotation::*;

    let mut pos = 50;
    let mut count = 0;
    for rot in rotations {
        match rot {
            Right(x) => pos = (pos + x) % 100,
            Left(x) => pos = (pos - x) % 100,
        }
        if pos == 0 {
            count += 1;
        }
    }
    print_answer("Part 1", 1191, count);
}

fn part2(rotations: &Vec<Rotation>) {
    let mut count = 0;
    let mut pos = 50;

    for rot in rotations {
        let (quot, rem) = quot_rem(rot.amount(), 100);
        count += quot;

        match rot {
            Rotation::Right(_) => {
                if pos + rem >= 100 {
                    count += 1;
                }
                pos = (pos + rem).rem_euclid(100);
            }
            Rotation::Left(_) => {
                if pos != 0 && pos - rem <= 0 {
                    count += 1;
                }
                pos = (pos - rem).rem_euclid(100);
            }
        }
    }

    print_answer("Part 2", 6858, count);
}

fn quot_rem(x: i32, y: i32) -> (i32, i32) {
    let quot = x / y;
    let rem = x.rem_euclid(y);
    (quot, rem)
}

struct LineReader<R> {
    reader: io::BufReader<R>,
    buffer: String,
}

impl<R: Read> LineReader<R> {
    fn new(r: R) -> LineReader<R> {
        return LineReader { reader: BufReader::new(r), buffer: String::new() }
    }
}

impl<R: io::Read> Iterator for LineReader<R> {
    type Item = Result<String, io::Error>;
    fn next(&mut self) -> Option<Self::Item> {
        self.buffer.clear();
        match self.reader.read_line(&mut self.buffer) {
            Err(err) => { return Some(Err(err)) },
            Ok(0) => return None,
            Ok(_) => {},
        }
        if self.buffer.ends_with('\n') {
            self.buffer.pop();
        }
        return Some(Ok(self.buffer.clone()))
    }
}

fn print_answer<T>(label: &str, expected: T, actual: T)
where T: Eq + Display
{
    let correct = expected == actual;
    println!("{label}: Expected: {expected}, Actual: {actual}, Correct: {correct}");
}
