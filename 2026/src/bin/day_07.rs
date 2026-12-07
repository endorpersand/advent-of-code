use std::collections::HashMap;

use z3::Solver;
use z3::ast::Complex;

fn main() {
    let input = std::fs::read_to_string("inputs/07.txt").unwrap();
    soln(&input);
}

type Coord = (i64, i64);
#[derive(Clone, Copy)]
enum Position<'a> {
    At(Coord),
    Offset {
        from: &'a str,
        delta: Coord
    },
    Between(&'a str, &'a str),
}
impl<'a> Position<'a> {
    fn keys<'b>(self, data: &'b mut [&'a str; 2]) -> &'b mut [&'a str] {
        match self {
            Position::At(_) => &mut data[..0],
            Position::Offset { from, .. } => { data[0] = from; &mut data[..1] },
            Position::Between(k0, k1) => { *data = [k0, k1]; &mut data[..] },
        }
    }
}
fn soln(input: &str) {
    let positions: Vec<_> = input.lines()
        .map(|line| {
            let (key, position) = line.split_once(" is ").unwrap();
            if let Some(args) = position.strip_prefix("between ") {
                let (k0, k1) = args.split_once(" and ").unwrap();
                (key, Position::Between(k0, k1))
            } else if let Some(args) = position.strip_prefix("at ") {
                let (s0, s1) = args.split_once(',').unwrap();
                let coord: Coord = (s0.parse().unwrap(), s1.parse().unwrap());
                (key, Position::At(coord))
            } else {
                let (delta_str, from) = position.split_once(" from ").unwrap();
                let (dxs, dys) = delta_str.split_once(',').unwrap();
                let delta = (dxs.parse().unwrap(), dys.parse().unwrap());
                (key, Position::Offset { from, delta })
            }
        })
        .collect();
    
    let gauss = |(re, im)| Complex::from_rationals(re, 1, im, 1);
    let solver = Solver::new();
    let mut consts = HashMap::new();
    for &(k, u) in &positions {
        for &key in std::iter::chain(&[k], &*u.keys(&mut [""; 2])) {
            consts.entry(key).or_insert_with_key(|k| Complex::fresh_const(k));
        }
    }
    for &(k, u) in &positions {
        solver.assert(consts[k].eq(match u {
            Position::Offset { from, delta } => &consts[from] + gauss(delta),
            Position::Between(k0, k1) => (&consts[k0] + &consts[k1]) / Complex::from_int(&2.into()),
            Position::At(c) => gauss(c)
        }));
    }

    let [s, x] = solver.check_and_get_model([&consts["SHOVEL"], &consts["X"]], false).unwrap();
    println!("SHOVEL: {s:?}");
    println!("X: {x:?}");
}
