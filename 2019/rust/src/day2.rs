mod advent_of_code;
mod intcode;

use advent_of_code::*;
use std::env;
use std::fs;
use intcode::{IntcodeComputer};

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
