fn main() {
    let input = std::fs::read_to_string("inputs/02.txt").unwrap();
    soln(&input);
}

fn index(c: u8) -> Option<i32> {
    b"oygbvr".iter().position(|&a| a == c).map(|n| n as i32 + 1)
}
fn compute_travel(program: &[i32]) -> i32 {
    program.len() as i32 * 6
    - (6 - program[0]).rem_euclid(6)
    - program.windows(2).map(|a| (a[0] - a[1]).rem_euclid(6)).sum::<i32>()
}
fn soln(input: &str) {
    let mut program: Vec<_> = input.bytes()
        .map(index)
            .collect::<Option<_>>()
            .unwrap();
    
    println!("p1: {}", compute_travel(&program));

    program.sort_by_key(|&i| -i);
    println!("p2: {}", compute_travel(&program));
}
