use std::collections::HashMap;

use z3::Solver;
use z3::ast::Real;

fn main() {
    let input = std::fs::read_to_string("inputs/07.txt").unwrap();
    soln(&input);
}

type Coord = (i32, i32);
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
    
    fn get_coord(k: &str) -> (Real, Real) {
        let x = Real::fresh_const(k);
        let y = Real::fresh_const(k);
        (x, y)
    }

    let solver = Solver::new();
    let mut consts = HashMap::new();
    for &(k, u) in &positions {
        for key in std::iter::chain([k], u.keys(&mut [""; 2]).iter().copied()) {
            consts.entry(key).or_insert_with_key(|k| get_coord(k));
        }
    }

    for &(k, u) in &positions {
        let (rx, ry) = &consts[k];
        match u {
            Position::Offset { from, delta: (dx, dy) } => {
                let (ix, iy) = &consts[from];
                solver.assert(rx.eq(ix + Real::from_int(&dx.into())));
                solver.assert(ry.eq(iy + Real::from_int(&dy.into())));
            },
            Position::Between(k0, k1) => {
                let (px, py) = &consts[k0];
                let (qx, qy) = &consts[k1];
                solver.assert(rx.eq((px + qx) / Real::from_int(&2.into())));
                solver.assert(ry.eq((py + qy) / Real::from_int(&2.into())));
            },
            Position::At((x, y)) => {
                solver.assert(rx.eq(Real::from_int(&x.into())));
                solver.assert(ry.eq(Real::from_int(&y.into())));
            }
        }
    }

    for [(s0, s1), (x0, x1)] in solver.solutions([&consts["SHOVEL"], &consts["X"]], false).take(100) {
        println!("SHOVEL: {:?}, {:?}", s0.as_rational(), s1.as_rational());
        println!("X: {:?}, {:?}", x0.as_rational(), x1.as_rational());
    }
}
