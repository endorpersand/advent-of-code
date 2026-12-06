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

    let corners: Vec<_> = adj_list.iter()
        .filter(|(_, v)| v.len() == 2)
        .map(|(&k, _)| k)
        .collect();
    let edges: Vec<_> = adj_list.iter()
        .filter(|(_, v)| v.len() == 3)
        .map(|(&k, _)| k)
        .collect();

    // Part 1
    let mut frontier: VecDeque<_> = std::iter::chain(&corners, &edges)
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

    let (center, _) = visited.iter()
        .max_by_key(|&(_, &v)| v)
        .unwrap();
    println!("p1: {center:?}");

    // Part 2:
    let sz = adj_list.len().isqrt();
    let mut grid = vec![vec![0; sz]; sz];
    
    let mut prev = corners[0];
    let mut curr = corners[0];
    
    grid[0][0] = corners[0];
    // Fill grid[0][..]
    #[expect(clippy::needless_range_loop)]
    for i in 1..(sz - 1) {
        let next = adj_list[&curr].iter()
            .copied()
            .find(|n| edges.contains(n) && n != &prev)
            .unwrap();

        grid[0][i] = next;
        (prev, curr) = (curr, next);
    }
    let next = adj_list[&curr].iter()
        .copied()
        .find(|n| corners.contains(n))
        .unwrap();
    grid[0][sz - 1] = next;
    
    // Fill grid[..][0]
    prev = grid[0][1];
    curr = corners[0];
    #[expect(clippy::needless_range_loop)]
    for i in 1..(sz - 1) {
        let next = adj_list[&curr].iter()
            .copied()
            .find(|n| edges.contains(n) && n != &prev)
            .unwrap();

        grid[i][0] = next;
        (prev, curr) = (curr, next);
    }
    let next = adj_list[&curr].iter()
        .copied()
        .find(|n| corners.contains(n))
        .unwrap();
    grid[sz - 1][0] = next;

    // Fill rest:
    for r in 1..sz {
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
    fn delta(l: usize, r: usize) -> isize {
        r.checked_signed_diff(l).unwrap()
    }
    let [
        (g1r, g1c),
        (g2r, g2c),
        // (g3r, g3c),
    ] = std::array::from_fn(|i| find(&grid, i + 1));

    let (e1x, e1y) = (47, 30);
    let (e2x, e2y) = (29, 59);
    // let (e3x, e3y) = (56, 35);

    let g12delta = (delta(g1r, g2r), delta(g1c, g2c));
    let e12delta = (delta(e1x, e2x), delta(e1y, e2y));

    let transpose = g12delta.0.abs() != e12delta.0.abs();
    let negx = g12delta.0 == -e12delta.0 || g12delta.0 == -e12delta.1;
    let negy = g12delta.1 == -e12delta.1 || g12delta.1 == -e12delta.0;

    let (grr, grc) = find(&grid, 2026);
    let g1rdelta = (delta(g1r, grr), delta(g1c, grc));
    let (mut e1rdx, mut e1rdy) = g1rdelta;
    if transpose {
        (e1rdx, e1rdy) = (e1rdy, e1rdx);
    }
    if negx {
        e1rdx = -e1rdx;
    }
    if negy {
        e1rdy = -e1rdy;
    }
    
    println!("{g12delta:?}, {e12delta:?}, {transpose}, {negx}, {negy}");
    let er = (e1x.wrapping_add_signed(e1rdx), e1y.wrapping_add_signed(e1rdy));
    println!("{er:?}");
}
