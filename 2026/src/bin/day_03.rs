fn main() {
    let input = std::fs::read_to_string("inputs/03.txt").unwrap();
    pt1(&input);
    pt2(&input);
}

fn comb2<T>(row: &[T]) -> impl Iterator<Item=(&T, &T)> {
    (0..row.len()).into_iter()
        .flat_map(move |i| ((i + 1)..row.len()).into_iter().map(move |j| (i, j)))
        .map(|(l, r)| (&row[l], &row[r]))
}
fn pt1(input: &str) {
    let points: Vec<Vec<usize>> = 
        input.lines()
            .map(|line| {
                line.bytes()
                    .enumerate()
                    .filter_map(|(c, b)| (b == b'#').then_some(c))
                    .collect()
            })
            .collect();

    let mut count = 0;
    for (i, row) in points.iter().enumerate() {
        for (&l, &r) in comb2(row) {
            let side = r - l;
            if points.get(i + side).is_some_and(|n| n.contains(&l) && n.contains(&r)) {
                count += 1;
            }
        }
    }

    println!("p1: {count}");
}

type Coord = (usize, usize);
fn compute_rest_of_square(p: Coord, q: Coord) -> Option<[Coord; 2]> {
    let (px, py) = p;
    let (qx, qy) = q;

    let dx = qx.checked_signed_diff(px)?;
    let dy = qy.checked_signed_diff(py)?;

    let r = (px.checked_sub_signed(dy)?, py.checked_add_signed(dx)?);
    let s = (qx.checked_sub_signed(dy)?, qy.checked_add_signed(dx)?);
    Some([r, s])
}
fn pt2(input: &str) {
    fn contains<T: Ord>(t: &[T], x: &T) -> bool {
        t.binary_search(x).is_ok()
    }
    let points: Vec<Coord> =
        input.lines().enumerate()
            .flat_map(|(r, line)| {
                line.bytes()
                    .enumerate()
                    .filter_map(move |(c, b)| (b == b'#').then_some((r, c)))
            })
            .collect();
    
    let mut count = 0;
    let mut it = points.iter();
    while let Some(&p) = it.next() {
        let rem = it.as_slice();
        count += it.clone()
            .filter(|&&q| {
                compute_rest_of_square(p, q)
                    .is_some_and(|[r, s]| contains(rem, &r) && contains(rem, &s))
            })
            .count();
    }
    println!("p2: {count}");
}
