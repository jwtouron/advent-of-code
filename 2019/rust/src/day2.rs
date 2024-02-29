mod advent_of_code;

use advent_of_code::*;
use std::env;
use std::fs;
use std::str::FromStr;

#[derive(Debug, Clone)]
struct IntcodeComputer {
    memory: Vec<u64>,
    ip: usize,
}

impl IntcodeComputer {
    fn new(memory: Vec<u64>) -> Self {
        Self { memory, ip: 0 }
    }

    fn step(&mut self) {
        match self.memory[self.ip] {
            1 => {
                let dst = self.memory[self.ip + 3] as usize;
                let parm1 = self.memory[self.ip + 1] as usize;
                let parm2 = self.memory[self.ip + 2] as usize;
                self.memory[dst] = self.memory[parm1] + self.memory[parm2];
                self.ip += 4;
            },
            2 => {
                let dst = self.memory[self.ip + 3] as usize;
                let parm1 = self.memory[self.ip + 1] as usize;
                let parm2 = self.memory[self.ip + 2] as usize;
                self.memory[dst] = self.memory[parm1] * self.memory[parm2];
                self.ip += 4;
            },
            99 => (),
            _ => unreachable!(),
        }
    }

    fn run(&mut self) {
        while self.memory[self.ip] != 99 {
            self.step();
        }
    }
}

impl FromStr for IntcodeComputer {
    type Err = ();

    fn from_str(s: &str) -> Result<Self, Self::Err> {
        let memory = s.trim()
            .split(",")
            .map(|x| x.parse().expect(&format!("bad parse: {x}")))
            .collect();
        Ok( Self { memory, ip: 0 } )
    }
}

fn part1(mut comp: IntcodeComputer) {
    comp.memory[1] = 12;
    comp.memory[2] = 2;
    comp.run();
    print_equality_test("Part 1: ", 6627023, comp.memory[0]);
}

fn part2(comp: IntcodeComputer) {
    let mut result = 0;
    'outer:
    for i in 1..=99 {
        for j in 1..=99 {
            let mut comp = comp.clone();
            comp.memory[1] = i;
            comp.memory[2] = j;
            comp.run();
            if comp.memory[0] == 19690720 {
                result = 100 * i + j;
                break 'outer;
            }
        }
    }
    print_equality_test("Part 2: ", 4019, result);
}

fn main() {
    let path = env::args().nth(1).unwrap_or("../input/day2.txt".into());
    let part1_comp: IntcodeComputer = fs::read_to_string(path).unwrap().parse().unwrap();
    let part2_comp = part1_comp.clone();
    part1(part1_comp);
    part2(part2_comp);
}
