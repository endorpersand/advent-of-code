use std::collections::hash_map::Entry;
use std::collections::{HashMap, VecDeque};

fn main() {
    let input = std::fs::read_to_string("inputs/06.txt").unwrap();
    soln(&input);
}

fn soln(input: &str) {
    let conns: Vec<_> = input.lines()
        .flat_map(|l| {
            let (start, conns) = l.split_once('-').unwrap();

            let s = start.parse().unwrap();
            conns.split(',')
                .map(|n| n.parse::<usize>().unwrap())
                .flat_map(move |n| [[s, n], [n, s]])
        })
        .collect();

    let mut adj_list = HashMap::new();
    for [l, r] in conns {
        adj_list.entry(l)
            .or_insert_with(Vec::new)
            .push(r);
    }

    let boundary: Vec<_> = adj_list.iter()
        .filter(|(_, v)| v.len() <= 3)
        .map(|(&k, _)| k)
        .collect();

    // Part 1
    let mut frontier: VecDeque<_> = boundary.iter()
        .map(|&k| (k, 0))
        .collect();
    let mut visited = HashMap::new();
    while let Some((k, d)) = frontier.pop_front() {
        if let Entry::Vacant(e) = visited.entry(k) {
            e.insert(d);

            frontier.extend({
                adj_list[&k].iter()
                    .filter(|&k| !visited.contains_key(k))
                    .map(|&k| (k, d + 1))
            });
        }
    }

    let (center, _) = visited.into_iter()
        .max_by_key(|&(_, d)| d)
        .unwrap();
    println!("p1: {center:?}");

    // Part 2:
    let sz = adj_list.len().isqrt();
    let mut grid = vec![vec![0; sz]; sz];
    
    let &corner = boundary.iter().find(|&k| adj_list[k].len() == 2).unwrap();
    let mut prev = corner;
    let mut curr = corner;
    
    // Fill grid[0][..]
    grid[0][0] = corner;
    for next in &mut grid[0][1..] {
        *next = adj_list[&curr].iter().copied()
            .find(|n| boundary.contains(n) && n != &prev)
            .unwrap();
        (prev, curr) = (curr, *next);
    }
    
    // Fill rest:
    for r in 1..sz {
        let exclude = r.checked_sub(2).map_or_else(|| grid[0][1], |rr| grid[rr][0]);
        grid[r][0] = adj_list[&grid[r - 1][0]].iter().copied()
            .find(|n| boundary.contains(n) && n != &exclude)
            .unwrap();

        for c in 1..sz {
            let nl = &adj_list[&grid[r - 1][c]];
            let nr = &adj_list[&grid[r][c - 1]];
            let vd = grid[r - 1][c - 1];

            let share = nl.iter()
                .copied()
                .find(|k| nr.contains(k) && k != &vd)
                .unwrap();
            
            grid[r][c] = share;
        }
    }

    fn find(grid: &[Vec<usize>], target: usize) -> (usize, usize) {
        grid.iter()
            .enumerate()
            .find_map(|(r, row)| {
                let c = row.iter().position(|&n| n == target)?;
                Some((r, c))
            })
            .unwrap()
    }
    fn delta(l: (usize, usize), r: (usize, usize)) -> (isize, isize) {
        let (lx, ly) = l;
        let (rx, ry) = r;
        (
            rx.checked_signed_diff(lx).unwrap(),
            ry.checked_signed_diff(ly).unwrap(),
        )
    }
    let [g1, g2] = std::array::from_fn(|i| find(&grid, i + 1));
    let e1 = (47, 30);
    let e2 = (29, 59);
    // let (e3x, e3y) = (56, 35);

    let (gdx, gdy) = delta(g1, g2);
    let (edx, edy) = delta(e1, e2);

    let transpose = gdx.abs() != edx.abs();
    let negx = gdx == -edx || gdx == -edy;
    let negy = gdy == -edy || gdy == -edx;

    let (mut erdx, mut erdy) = delta(g1, find(&grid, 2026));
    if transpose {
        (erdx, erdy) = (erdy, erdx);
    }
    if negx {
        erdx = -erdx;
    }
    if negy {
        erdy = -erdy;
    }
    
    let er = (e1.0.wrapping_add_signed(erdx), e1.1.wrapping_add_signed(erdy));
    println!("{er:?}");
}
