use std::fmt::Write;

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
    fn from_movement(source: Coord, target: Coord) -> Self {
        let (sr, sc) = source;
        let (tr, tc) = target;

        match tr.checked_signed_diff(sr).zip(tc.checked_signed_diff(sc)).unwrap() {
            (-1, 0) => Self::Up,
            (1, 0) => Self::Down,
            (0, -1) => Self::Left,
            (0, 1) => Self::Right,
            _ => unreachable!("bad movement")
        }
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
fn soln(input: &str) {
    let grid = input
        .lines()
        .map(|l| l.as_bytes().iter().map(|&b| b.into()).collect())
        .collect();
    let mut grid = Grid { grid };

    let (n_rows, n_cols) = grid.dims();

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

    let count_traces = grid
        .grid
        .iter()
        .flatten()
        .filter(|&&t| t != Tile::Obs)
        .count();

    const START: Coord = (0, 0);
    const END: Coord = (1, 0);

    let mut path = vec![START];
    let mut frontier = vec![((0, 1), 1, Dir::Right)];

    println!("{grid}");

    while let Some((curr, len, enter_from)) = frontier.pop() {
        path.truncate(len);
        if !path.contains(&curr) {
            path.push(curr);
            if curr == END {
                break;
            }

            let mut acceptable_dirs = vec![];
            for d in Dir::ALL {
                if d.inverse() != enter_from
                    && let Some(c) = d.move_coord(curr)
                    && let Some(t) = grid.get(c)
                {
                    // Don't allow transferring to the end until
                    // we've traversed literally everything else
                    if c == END && path.len() + 1 < count_traces {
                        continue;
                    }
                    match t.passable_in_dir(d.inverse()) {
                        Some(false) => continue,
                        Some(true) => {
                            acceptable_dirs = vec![(c, d)];
                            break;
                        }
                        None => {
                            acceptable_dirs.push((c, d));
                        }
                    }
                }
            }
            frontier.extend({ acceptable_dirs.into_iter().map(|(c, d)| (c, path.len(), d)) })
        }
    }

    assert_eq!(path.last(), Some(&END), "expected path to loop");
    path.push((0, 0));
    for &[prev, curr, next] in path.array_windows() {
        if grid[curr] == Tile::None {
            grid[curr] = Tile::from_dirs([
                Dir::from_movement(curr, prev),
                Dir::from_movement(curr, next)
            ]);
        }
    }

    println!("p2: {}", grid.print_time());
}

#[derive(Default)]
struct Progress {
    i: usize
}
impl Progress {
    fn tick(&mut self, f: impl FnOnce(usize)) {
        if self.i.is_multiple_of(10000) {
            f(self.i);
        }
        self.i += 1;
    }
}