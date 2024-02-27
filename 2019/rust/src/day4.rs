use std::marker::PhantomData;

#[derive(Debug)]
struct NumberIterator<'a> {
    current: [u8; 6],
    last: [u8; 6],
    first: bool,
    phantom: PhantomData<&'a usize>,
}

impl<'a> NumberIterator<'a> {
    fn new(first: &str, last: &str) -> Self {
        assert!(first.len() == 6);
        assert!(last.len() == 6);
        let mut num = NumberIterator { current: [0; 6], last: [0; 6], first: true, phantom: PhantomData };
        for (i, c) in first.bytes().enumerate() {
            num.current[i] = c - 48;
        }
        for (i, c) in last.bytes().enumerate() {
            num.last[i] = c - 48;
        }
        num
    }
}

impl<'a> Iterator for NumberIterator<'a> {
    type Item = &'a [u8; 6];

    fn next(&mut self) -> Option<Self::Item> {
        if self.current == self.last {
            return None
        }
        let iter = unsafe { std::mem::transmute::<&mut Self, &'a mut Self>(self) };
        if self.first {
            self.first = false;
            return Some(&iter.current)
        }
        let mut carry = true;
        let mut i: i64 = 5;
        while carry && i >= 0 {
            iter.current[i as usize] += 1;
            if iter.current[i as usize] == 10 {
                iter.current[i as usize] = 0;
            } else {
                carry = false
            }
            i -= 1;
        }
        Some(&iter.current)
    }
}

fn main() {
    println!("hello");
    println!("{:?}", NumberIterator::new("123456", "123458"));
    for num in NumberIterator::new("123456", "123458") {
        println!("{num:?}");
    }
}
