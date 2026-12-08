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
        let range: Vec<_> = self.get_si_range(self.start, self.length)
            .map(|n| reduce_while_ge(n, self.seed.len()))
            .map(|n| self.seed.as_bytes()[n])
            .collect();

        String::try_from(range).unwrap()
        // let mut s = self.seed.as_bytes().to_vec();
        // let mut l = 1;
        // while s.len() < self.start + self.length {
        //     s.extend_from_within(l-1..2*l - 1);
        //     let len = s.len();
        //     s[len - l..].reverse();

        //     l += 1;
        // }

        // String::try_from(s[self.start .. self.start + self.length].to_vec())
        //     .unwrap()
    }

    fn get_si(&self, n: usize) -> SumIndex {
        get_si(n, self.seed.len())
    }
    fn get_si_range(&self, n: usize, len: usize) -> impl Iterator<Item = SumIndex> {
        let start = self.get_si(n);
        std::iter::successors(Some(start), |&n| Some(si_pl1(n)))
            .take(len)
    }
}

fn cons_sum(n: usize) -> usize {
    n * (n + 1) / 2
}

type SumIndex = (usize, usize);

fn get_si(n: usize, len: usize) -> SumIndex {
    if let Some(d) = n.checked_sub(len) {
        let (s, start) = (1..).map(|i| (i, cons_sum(i - 1)))
            .take_while(|&(_, s)| s <= d)
            .last()
            .unwrap();
        (s, d - start)
    } else {
        (0, n)
    }
}
fn si_pl1(n: SumIndex) -> SumIndex {
    let (s, i) = n;
    if s <= i + 1 {
        (s + 1, 0)
    } else {
        (s, i + 1)
    }
}
fn reduce(n: SumIndex) -> usize {
    let (s, i) = n;
    s - 1 + s - 1 - i
}
fn reduce_while_ge(n: SumIndex, len: usize) -> usize {
    let mut curr = reduce(n);
    while curr >= len {
        curr = reduce(get_si(curr, len));
    }
    curr
}

fn soln(input: &str) {
    let mut pwd = Password::parse(input).unwrap();
    // println!("{}", pwd.get_password());
    assert_eq!(pwd.get_password(), "gfdnbpnvpfdnvrgf");
    println!("pass");
    
    pwd.start += 100000000000000;
    println!("{:?}", pwd.get_si_range(pwd.start, pwd.length).collect::<Vec<_>>());
    println!("{}", pwd.get_password());
}

