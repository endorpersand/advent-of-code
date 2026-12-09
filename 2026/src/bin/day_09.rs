use std::fmt::Write;

use petgraph::unionfind::UnionFind;

fn main() {
    let input = std::fs::read_to_string("inputs/09.txt").unwrap();
    soln(&input);
}

#[derive(PartialEq, Eq, PartialOrd, Ord, Clone, Copy, Debug, Hash)]
enum Dir {
    Up = 0,
    Down = 1,
    Left = 2,
    Right = 3,
}
impl Dir {
    const ALL: [Self; 4] = [Self::Up, Self::Down, Self::Left, Self::Right];
    fn inverse(self) -> Self {
        match self {
            Dir::Up => Dir::Down,
            Dir::Down => Dir::Up,
            Dir::Left => Dir::Right,
            Dir::Right => Dir::Left,
        }
    }
    fn move_coord(self, coord: Coord) -> Option<Coord> {
        let (r, c) = coord;
        Some(match self {
            Dir::Up => (r.checked_sub(1)?, c),
            Dir::Down => (r.checked_add(1)?, c),
            Dir::Left => (r, c.checked_sub(1)?),
            Dir::Right => (r, c.checked_add(1)?),
        })
    }
}

#[derive(PartialEq, Eq, PartialOrd, Ord, Clone, Copy)]
enum Tile {
    None,
    Obs,
    UD,
    LR,
    DR,
    DL,
    UR,
    UL,
}
impl Tile {
    fn base_time(&self) -> usize {
        match self {
            Tile::None => 0,
            Tile::Obs => 0,
            // | takes 2 microseconds to print.
            Tile::UD => 2,
            // - takes 3 microseconds to print.
            Tile::LR => 3,
            // F takes 5 microseconds to print.
            Tile::DR => 5,
            // 7 takes 7 microseconds to print.
            Tile::DL => 7,
            // L takes 11 microseconds to print.
            Tile::UR => 11,
            // J takes 13 microseconds to print.
            Tile::UL => 13,
        }
    }
    fn passable(&self) -> u8 {
        match self {
            Tile::None => 0b1111,
            Tile::Obs => 0b0000,
            Tile::UD => 0b0011,
            Tile::LR => 0b1100,
            Tile::DR => 0b1010,
            Tile::DL => 0b0110,
            Tile::UR => 0b1001,
            Tile::UL => 0b0101,
        }
    }
    fn passable_in_dir(&self, d: Dir) -> Option<bool> {
        match self {
            Tile::None => None,
            _ => Some(self.passable() & (1 << (d as u8)) != 0),
        }
    }
    fn from_channels(chans: [Option<bool>; 4]) -> Option<Self> {
        let mut count_t = 0;
        let mut count_f = 0;
        let mut count_u = 0;
        for c in chans {
            match c {
                Some(true) => count_t += 1,
                Some(false) => count_f += 1,
                None => count_u += 1,
            }
        }

        let chans = match (count_t, count_f, count_u) {
            // Remaining need to be false
            (2, _, _) => Some(chans.map(|c| c.unwrap_or(false))),
            // Remaining need to be true
            (_, 2, _) => Some(chans.map(|c| c.unwrap_or(true))),
            // Not enough information to determine
            _ => None,
        }?;

        let mut it = std::iter::zip(Dir::ALL, chans).filter_map(|(d, c)| c.then_some(d));
        let dirs = Option::zip(it.next(), it.next()).unwrap().into();
        Some(Self::from_dirs(dirs))
    }
    fn from_dirs(mut dirs: [Dir; 2]) -> Self {
        dirs.sort();
        match dirs {
            [Dir::Up, Dir::Down] => Tile::UD,
            [Dir::Left, Dir::Right] => Tile::LR,
            [Dir::Down, Dir::Right] => Tile::DR,
            [Dir::Down, Dir::Left] => Tile::DL,
            [Dir::Up, Dir::Right] => Tile::UR,
            [Dir::Up, Dir::Left] => Tile::UL,
            _ => unreachable!("configuration should not be constructible"),
        }
    }
    fn into_dirs(self) -> Option<[Dir; 2]> {
        match self {
            Tile::UD => Some([Dir::Up, Dir::Down]),
            Tile::LR => Some([Dir::Left, Dir::Right]),
            Tile::DR => Some([Dir::Down, Dir::Right]),
            Tile::DL => Some([Dir::Down, Dir::Left]),
            Tile::UR => Some([Dir::Up, Dir::Right]),
            Tile::UL => Some([Dir::Up, Dir::Left]),
            _ => None,
        }
    }
}
impl From<u8> for Tile {
    fn from(value: u8) -> Self {
        match value {
            b'#' => Self::Obs,
            b'|' => Self::UD,
            b'-' => Self::LR,
            b'F' => Self::DR,
            b'7' => Self::DL,
            b'L' => Self::UR,
            b'J' => Self::UL,
            _ => Self::None,
        }
    }
}
impl std::fmt::Debug for Tile {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_char(match self {
            Self::None => '.',
            Self::Obs => '#',
            Self::UD => '|',
            Self::LR => '-',
            Self::DR => 'F',
            Self::DL => '7',
            Self::UR => 'L',
            Self::UL => 'J',
        })
    }
}
struct Grid {
    grid: Vec<Vec<Tile>>,
}
type Coord = (usize, usize);
impl Grid {
    fn get(&self, coord: Coord) -> Option<Tile> {
        let (r, c) = coord;
        self.grid.get(r)?.get(c).copied()
    }
    fn neighbors(&self, coord: Coord) -> [Option<Tile>; 4] {
        Dir::ALL.map(|d| self.get(d.move_coord(coord)?))
    }
    fn dims(&self) -> (usize, usize) {
        (self.grid.len(), self.grid[0].len())
    }
    fn print_time(&self) -> usize {
        self.grid
            .iter()
            .enumerate()
            .map(|(r, row)| {
                row.iter()
                    .enumerate()
                    .map(|(c, el)| (1 + r + 1000 * c) * el.base_time())
                    .sum::<usize>()
            })
            .sum()
    }
}
impl std::ops::Index<Coord> for Grid {
    type Output = Tile;

    fn index(&self, index: Coord) -> &Self::Output {
        let (r, c) = index;
        &self.grid[r][c]
    }
}
impl std::ops::IndexMut<Coord> for Grid {
    fn index_mut(&mut self, index: Coord) -> &mut Self::Output {
        let (r, c) = index;
        &mut self.grid[r][c]
    }
}
impl std::fmt::Display for Grid {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        for row in &self.grid {
            for el in row {
                write!(f, "{el:?}")?;
            }
            writeln!(f)?;
        }

        Ok(())
    }
}

fn coord_iter(dims: (usize, usize)) -> impl Iterator<Item = Coord> {
    let (n_rows, n_cols) = dims;
    (0..n_rows).flat_map(move |r| (0..n_cols).map(move |c| (r, c)))
}
fn soln(input: &str) {
    let grid = input
        .lines()
        .map(|l| l.as_bytes().iter().map(|&b| b.into()).collect())
        .collect();
    let mut grid = Grid { grid };

    let dims @ (n_rows, n_cols) = grid.dims();

    // Part 1:
    let mut changed = true;
    while changed {
        changed = false;
        // Check for each coord:
        for r in 0..n_rows {
            for c in 0..n_cols {
                if matches!(grid[(r, c)], Tile::None) {
                    let neighbors = grid.neighbors((r, c));
                    let channels = std::array::from_fn(|i| {
                        neighbors[i]
                            .map_or(Some(false), |n| n.passable_in_dir(Dir::ALL[i].inverse()))
                    });

                    if let Some(t) = Tile::from_channels(channels) {
                        grid[(r, c)] = t;
                        changed = true;
                    }
                }
            }
        }
    }

    println!("p1: {}", grid.print_time());
    // println!("{grid}");

    // Update components:
    let count_obs = grid
        .grid
        .iter()
        .flatten()
        .filter(|&&t| t == Tile::Obs)
        .count();

    let mut components = UnionFind::<usize>::new(n_cols * n_rows);
    let mut component_len = components.len();
    let uf_encode = |(r, c)| r * n_cols + c;
    let update = |components: &mut UnionFind<usize>, len: &mut usize, p, t| {
        let up = uf_encode(p);
        if let Some(dd) = Tile::into_dirs(t) {
            for d in dd {
                let q = d.move_coord(p).unwrap();
                let uq = uf_encode(q);
                if components.union(up, uq) {
                    *len -= 1;
                }
            }
        }
    };
    // Construct current set of components:
    for p in coord_iter(dims) {
        update(&mut components, &mut component_len, p, grid[p]);
    }
    
    let mut changed = true;
    while changed {
        changed = false;
        // Check for each coord:
        for p in coord_iter(dims) {
            if matches!(grid[p], Tile::None) {
                let neighbors = grid.neighbors(p);
                // Check if a channel is already forced to exist:
                let mut channels = std::array::from_fn(|i| {
                    neighbors[i].map_or(Some(false), |n| n.passable_in_dir(Dir::ALL[i].inverse()))
                });
                
                if component_len > count_obs + 1 {
                    for (d, chan) in std::iter::zip(Dir::ALL, &mut channels) {
                        if chan.is_none() {
                            let q = d.move_coord(p).unwrap();
                            if components.equiv(uf_encode(p), uf_encode(q)) {
                                chan.replace(false);
                            }
                        }
                    }
                }

                if let Some(t) = Tile::from_channels(channels) {
                    grid[p] = t;
                    update(&mut components, &mut component_len, p, t);
                    changed = true;
                }
            }
        }
    }

    // println!("{grid}");
    println!("p2: {}", grid.print_time());
}
