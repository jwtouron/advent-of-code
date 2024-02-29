use std::str::FromStr;

#[derive(Debug, Clone)]
pub struct IntcodeComputer {
    pub memory: Vec<u64>,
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

    pub fn run(&mut self) {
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
