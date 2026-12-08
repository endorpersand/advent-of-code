fn main() {
    let input = std::fs::read_to_string("inputs/08.txt").unwrap();
    soln(&input);
}

struct Password<'a> {
    seed: &'a str,
    start: usize,
    length: usize
}
impl<'a> Password<'a> {
    fn parse(input: &'a str) -> Option<Self> {
        let mut lines = input.lines();
        Some(Self {
            seed: lines.next()?.strip_prefix("Seed: ")?,
            start: lines.next()?.strip_prefix("Password start: ")?.parse::<usize>().ok()? - 1,
            length: lines.next()?.strip_prefix("Password length: ")?.parse().ok()?,
        })
    }

    fn get_password(&self) -> String {
        (self.start .. self.start + self.length)
            .map(|n| reduce(n, self.seed.len()))
            .map(|n| self.seed.as_bytes()[n])
            .collect::<Vec<_>>()
            .try_into()
            .unwrap()
    }
}

fn cons_sum(n: usize) -> usize {
    n * (n + 1) / 2
}
fn reduce1(n: usize) -> usize {
    let s = ((8 * n + 1).isqrt() - 1) / 2;
    s + cons_sum(s + 1) - n - 1
}
fn reduce(mut curr: usize, len: usize) -> usize {
    while let Some(d) = curr.checked_sub(len) {
        curr = reduce1(d);
    }
    curr
}

fn soln(input: &str) {
    let mut pwd = Password::parse(input).unwrap();
    println!("pt1: {}", pwd.get_password());
    
    pwd.start += 100000000000000;
    println!("pt2: {}", pwd.get_password());
}

