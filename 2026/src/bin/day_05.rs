use std::collections::{BTreeMap, HashSet};

fn main() {
    let input = std::fs::read_to_string("inputs/05.txt").unwrap();
    pt1(&input);
    pt2(&input);
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Op {
    Append(i32),
    Multiply(i32),
    Divide(i32),
    Replace { sub: u8, with: u8 },
    Oct,
    Backspace
}
impl Op {
    fn parse(s: &str) -> Self {
        let inner = s.strip_circumfix('[', ']').unwrap();
        match inner {
            "bksp" => Self::Backspace,
            "oct" => Self::Oct,
            n if let Ok(v) = n.parse() => Self::Append(v),
            n if let Some(s) = n.strip_prefix('*') && let Ok(v) = s.parse() => Self::Multiply(v),
            n if let Some(s) = n.strip_prefix('/') && let Ok(v) = s.parse() => Self::Divide(v),
            n if let Some((l, r)) = n.split_once("->")
                && let &[sub] = l.as_bytes()
                && let &[with] = r.as_bytes()
                => Self::Replace { sub, with },
            _ => panic!("Not parseable")
        }
    }
}

#[derive(Clone)]
struct Data(Vec<u8>);
impl Data {
    fn as_value(&self) -> i32 {
        if self.0.is_empty() {
            return 0;
        }

        str::from_utf8(&self.0)
            .unwrap()
            .parse()
            .unwrap()
    }
    fn set_value(&mut self, string: String) {
        self.0 = string.into_bytes();
    }
    fn extend_value(&mut self, string: String) {
        self.0.extend(string.into_bytes())
    }
    fn apply(&mut self, op: Op) {
        match op {
            Op::Append(d) if &self.0 == b"0" => self.set_value(d.to_string()),
            Op::Append(d) => self.extend_value(d.to_string()),

            Op::Multiply(v) => self.set_value((self.as_value() * v).to_string()),
            Op::Divide(v) => self.set_value((self.as_value() / v).to_string()),
            Op::Replace { sub, with } => for d in &mut self.0 {
                if *d == sub { *d = with }
            },
            Op::Oct => self.set_value(format!("{:o}", self.as_value())),
            Op::Backspace => { self.0.pop(); },
        }
    }

    fn from_int(data: i32) -> Self {
        let s = data.to_string();
        if s.len() > 4 {
            panic!("data too big");
        }
        Self(s.into_bytes())
    }
    fn set_value2(&mut self, string: String) {
        if string.len() <= 4 {
            self.0 = string.into_bytes();
        }
    }
    fn extend_value2(&mut self, string: String) {
        if self.0.len() + string.len() <= 4 {
            self.0.extend(string.into_bytes());
        }
    }
    fn apply2(&mut self, op: Op) {
        match op {
            Op::Append(d) if &self.0 == b"0" => self.set_value2(d.to_string()),
            Op::Append(d) => self.extend_value2(d.to_string()),

            Op::Multiply(v) => self.set_value2((self.as_value() * v).to_string()),
            Op::Divide(v) => self.set_value2((self.as_value() / v).to_string()),
            Op::Replace { sub, with } => for d in &mut self.0 {
                if *d == sub { *d = with }
            },
            Op::Oct => self.set_value2(format!("{:o}", self.as_value())),
            Op::Backspace => { self.0.pop(); },
        }
    }
}
impl Default for Data {
    fn default() -> Self {
        Self(vec![b'0'])
    }
}

fn product<T: Copy>(data: &[T], n: u32) -> impl DoubleEndedIterator<Item = Vec<T>> {
    let len = data.len();
    (0..len.pow(n))
        .map(move |mut i| {
            let mut comb = Vec::with_capacity(n as usize);
            for _ in 0..n {
                comb.push(data[i % len]);
                i /= len;
            }
            comb
        })
}
fn pt1(input: &str) {
    let ops: Vec<_> = input.split(' ')
        .map(Op::parse)
        .collect();
    println!("{ops:?}");

    let matches: BTreeMap<_, _> = product(&ops, 0)
        .chain(product(&ops, 1))
        .chain(product(&ops, 2))
        .chain(product(&ops, 3))
        .map(|ops| {
            let mut data = Data::default();
            for &op in &ops { data.apply(op); }
            (data.as_value(), ops)
        })
        .rev()
        .collect();
    println!("{matches:?}");
    println!("{:?}", matches.keys().sum::<i32>());
}
fn pt2(input: &str) {
    let ops: Vec<_> = input.split(' ')
        .map(Op::parse)
        .collect();
    println!("{ops:?}");

    let mut matches = <HashSet<_>>::from_iter([0]);
    for i in 1.. {
        println!("{i:?}");
        let new_matches: HashSet<_> = matches.iter()
            .map(|&m| Data::from_int(m))
            .flat_map(|d| {
                ops.iter().map(move |&op| {
                    let mut d = d.clone();
                    d.apply2(op);
                    d.as_value()
                })
            })
            .collect();

        let old_len = matches.len();
        matches.extend(new_matches);
        if old_len == matches.len() {
            break;
        }
    }
    println!("{:?}", matches.iter().sum::<i32>());
}