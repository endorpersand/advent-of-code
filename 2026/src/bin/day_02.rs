fn main() {
    let input = std::fs::read_to_string("inputs/02.txt").unwrap();
    soln(&input);
}

fn compute_travel(program: &[usize]) -> usize {
    let mut curr = 0;
    let mut traveled = 0;
    for &n in program {
        let delta = n as isize - curr as isize;
        traveled += match (1..=6).contains(&delta) {
            true => delta,
            false => delta + 6
        } as usize;
        curr = n;
    }
    traveled
}
fn soln(input: &str) {
    let program: Vec<_> = input.bytes()
        .map(|c| match c {
            b'r' => Some(0),
            b'o' => Some(1),
            b'y' => Some(2),
            b'g' => Some(3),
            b'b' => Some(4),
            b'v' => Some(5),
            _ => None
        })
            .collect::<Option<_>>()
            .unwrap();
    
    println!("p1: {}", compute_travel(&program));

    let mut ctr: [_; 6] = std::array::from_fn(|i| (i, 0));
    for &n in &program {
        ctr[n].1 += 1;
    }

    ctr.reverse();
    ctr.rotate_right(1);
    let program: Vec<_> = ctr.into_iter()
        .flat_map(|(n, ct)| vec![n; ct])
        .collect();
    println!("p2: {}", compute_travel(&program));
}