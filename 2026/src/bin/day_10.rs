use std::collections::hash_map::Entry;
use std::collections::{HashMap, VecDeque};

use pathfinding::NodeRefs;
use pathfinding::directed::astar::astar;
use pathfinding::directed::bfs::{bfs_bidirectional, bfs_reach};

fn main() {
    let input = std::fs::read_to_string("inputs/10.txt").unwrap();
    soln(&input);
}

type Coord = (usize, usize);
fn coord_add((r, c): Coord, (dr, dc): (isize, isize)) -> Option<Coord> {
    r.checked_add_signed(dr).zip(c.checked_add_signed(dc))
}
struct Region {
    // true = passable
    grid: Vec<Vec<bool>>,
    robots: Vec<Coord>,
    shelters: Vec<Coord>,
}
impl Region {
    fn move_coord(&self, coord: Coord, delta: (isize, isize)) -> Option<Coord> {
        let ncoord @ (nr, nc) = coord_add(coord, delta)?;
        let &tile = self.grid.get(nr)?.get(nc)?;
        tile.then_some(ncoord)
    }

    fn neighbors(&self, coord: Coord) -> impl Iterator<Item = Coord> {
        [
            (-1, 0), // U
            (1, 0),  // D
            (0, -1), // L
            (0, 1),  // R
        ]
        .into_iter()
        .filter_map(move |d| self.move_coord(coord, d))
    }
    fn instructions_needed(&self) -> usize {
        self.robots
            .iter()
            .map(|start| {
                bfs_bidirectional(
                    start,
                    NodeRefs::from_iter(&self.shelters),
                    |&s| self.neighbors(s),
                    |&s| self.neighbors(s),
                )
                .unwrap()
                .len()
                    - 1
            })
            .sum()
    }

    fn find_shelter(&self, c: Coord) -> Option<Coord> {
        bfs_reach(c, |&c| self.neighbors(c)).find(|s| self.shelters.contains(s))
    }
    fn neighbors_bc(&self, coords: Vec<Coord>) -> impl Iterator<Item = Vec<Coord>> {
        [
            (-1, 0), // U
            (1, 0),  // D
            (0, -1), // L
            (0, 1),  // R
        ]
        .into_iter()
        .map(move |d| {
            coords
                .iter()
                .map(|&c| self.move_coord(c, d).unwrap_or(c))
                .collect()
        })
    }
    fn instructions_needed_bc(&self) -> usize {
        // Precompute all distances:
        let mut frontier: VecDeque<_> = self.shelters.iter().map(|&c| (c, 0)).collect();
        let mut distances: HashMap<_, _> = frontier.iter().copied().collect();
        while let Some((c, d)) = frontier.pop_front() {
            for n in self.neighbors(c) {
                if let Entry::Vacant(e) = distances.entry(n) {
                    e.insert(d + 1);
                    frontier.push_back((n, d + 1));
                }
            }
        }

        let end: Vec<_> = self
            .robots
            .iter()
            .map(|&r| self.find_shelter(r).unwrap())
            .collect();

        astar(
            &self.robots,
            |s| self.neighbors_bc(s.to_vec()).map(|x| (x, 1)),
            |s| s.iter().map(|start| distances[start]).max().unwrap(),
            |s| s == &end,
        )
        .unwrap()
        .0
        .len()
            - 1
    }

    fn parse_from(s: &str) -> Self {
        let mut robots = vec![];
        let mut shelters = vec![];
        let grid = s
            .lines()
            .enumerate()
            .map(|(r, row)| {
                row.bytes()
                    .enumerate()
                    .map(|(c, cell)| match cell {
                        b'#' => false,
                        b'.' => true,
                        b'@' => {
                            robots.push((r, c));
                            true
                        }
                        b'S' => {
                            shelters.push((r, c));
                            true
                        }
                        _ => unreachable!(),
                    })
                    .collect()
            })
            .collect();

        Self {
            grid,
            robots,
            shelters,
        }
    }
}
fn soln(input: &str) {
    let regions: Vec<Region> = input.split("\n\n").map(Region::parse_from).collect();

    let total: usize = regions.iter().map(|r| r.instructions_needed()).product();
    println!("pt1: {total}");

    let total: usize = regions.iter().map(|r| r.instructions_needed_bc()).product();
    println!("pt2: {total}");
}
