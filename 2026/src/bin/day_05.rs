use std::collections::HashSet;

fn main() {
    let input = std::fs::read_to_string("inputs/05.txt").unwrap();
    soln(&input);
}

type Num = u32;
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Op {
    Append(Num),
    Multiply(Num),
    Divide(Num),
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
            n if let &[sub, b'-', b'>', with] = n.as_bytes() => Self::Replace { sub, with },
            _ => panic!("Not parseable")
        }
    }
}

fn digit_len(n: Num) -> u32 {
    n.checked_ilog10().unwrap_or(0) + 1
}

fn apply(a: Num, op: Op) -> Num {
    match op {
        Op::Append(d) => a * (10 as Num).pow(digit_len(d)) + d,
        Op::Multiply(v) => a * v,
        Op::Divide(v) => a / v,
        Op::Replace { sub, with } => {
            let mut string = a.to_string().into_bytes();
            for d in &mut string {
                if *d == sub { *d = with }
            }
            str::from_utf8(&string).unwrap().parse().unwrap()
        },
        Op::Oct => format!("{a:o}").parse().unwrap(),
        Op::Backspace => a / 10,
    }
}
fn apply_set(set: &mut HashSet<Num>, ops: &[Op], len_bound: Option<u32>) -> bool {
    let new_results: HashSet<_> = set.iter()
        .flat_map(|&d| ops.iter().map(move |&op| apply(d, op)))
        .filter(|&n| len_bound.is_none_or(|b| digit_len(n) <= b))
        .collect();

    let old_len = set.len();
    set.extend(new_results);
    old_len != set.len()
}

fn soln(input: &str) {
    let ops: Vec<_> = input.split(' ')
        .map(Op::parse)
        .collect();

    let mut matches = HashSet::from_iter([0]);
    (1..=3)
        .take_while(|_| apply_set(&mut matches, &ops, None))
        .for_each(|_| ());
    println!("pt1: {}", matches.iter().sum::<Num>());
    
    let mut matches = HashSet::from_iter([0]);
    (1..)
        .take_while(|_| apply_set(&mut matches, &ops, Some(4)))
        .for_each(|_| ());
    println!("pt2: {}", matches.iter().sum::<Num>());
}