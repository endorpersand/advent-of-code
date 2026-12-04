fn main() {
    let input = std::fs::read_to_string("inputs/04.txt").unwrap();
    soln(&input);
}

fn compute_min_loop(s: &str) -> usize {
    let bytes = s.as_bytes();

    let len = bytes.len();
    (1..=len)
        .find(|&n| {
            let mut overlap = vec![None; n];
            for chunk in bytes.chunks(n) {
                for (l, &r) in std::iter::zip(&mut overlap, chunk) {
                    if r == b'?' { continue; }
                    if l.is_some_and(|inner| inner != r) {
                        return false;
                    }

                    l.replace(r);
                }
            }
            true
        })
        .unwrap()
}
fn soln(input: &str) {
    let pt1: usize = input.lines()
        .map(compute_min_loop)
        .sum();
    println!("pt1: {pt1}");

    let joined: String = input.lines().collect();
    let pt2 = compute_min_loop(&joined);
    println!("pt2: {pt2}");
}