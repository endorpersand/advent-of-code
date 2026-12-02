fn main() {
    let input = std::fs::read_to_string("inputs/01.txt").unwrap();
    soln(&input);
}

fn soln(input: &str) {
    let mut ctr = Vec::from_fn(1000, |i| (i, 0));
    for line in input.lines() {
        let n: usize = line.parse().unwrap();
        ctr[n].1 += 1;
    }
    let mut d = Vec::from_iter(ctr);
    d.retain(|e| e.1 != 0);
    d.sort_by_key(|e| -e.1);

    println!("p1: {}", d.iter().take(3).fold(1, |a, c| a * c.0));
    println!("p2: {}", d.iter().rev().take(3).fold(1, |a, c| a * c.0));
}