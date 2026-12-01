use std::collections::HashMap;

fn main() {
    let input = std::fs::read_to_string("inputs/01.txt").unwrap();
    soln(&input);
}

fn soln(input: &str) {
    let mut ctr = HashMap::new();
    for line in input.lines() {
        let n: usize = line.parse().unwrap();
        *ctr.entry(n).or_insert(0usize) += 1;
    }
    let mut d = Vec::from_iter(ctr);
    d.sort_by_key(|&(_, c)| !c);

    println!("p1: {}", d[..3].iter().fold(1, |acc, &(cv, _)| acc * cv));
    
    d.reverse();
    println!("p2: {}", d[..3].iter().fold(1, |acc, &(cv, _)| acc * cv));
}