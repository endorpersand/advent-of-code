use pathfinding::NodeRefs;
use pathfinding::directed::bfs::{bfs, bfs_bidirectional};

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

    fn neighbors_bc(&self, coords: &[Option<Coord>]) -> impl Iterator<Item = Vec<Option<Coord>>> {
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
                .map(|mc| {
                    mc.map(|c| self.move_coord(c, d).unwrap_or(c))
                        .filter(|nc| !self.shelters.contains(nc))
                })
                .collect()
        })
        .filter(move |superposition| coords != superposition)
    }
    fn instructions_needed_bc(&self) -> usize {
        let start: Vec<_> = self.robots.iter().map(|&s| Some(s)).collect();
        bfs(
            &start,
            |s| self.neighbors_bc(s).collect::<Vec<_>>(),
            |s| s.iter().all(|end| end.is_none()),
        )
        .unwrap()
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
