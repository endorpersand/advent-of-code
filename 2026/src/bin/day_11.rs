use std::collections::BTreeMap;
use std::ops::{Bound, Range, RangeBounds};
fn main() {
    let input = std::fs::read_to_string("inputs/11.txt").unwrap();
    soln(&input);
}

// Arbitrary bounds to freely allow ops without overflowing.
const MIN: i64 = -2i64.pow(52);
const MAX: i64 = 2i64.pow(52);
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
struct Op {
    negate: bool,
    add: i64
}
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Split {
    Lt(i64),
    Gt(i64)
}
impl Split {
    fn parse(self) -> (bool /* apply is lt (F), ge (T) */, i64) {
        match self {
            Split::Lt(t) => (false, t),
            Split::Gt(t) => (true, t + 1),
        }
    }
}
impl RangeBounds<i64> for Split {
    fn start_bound(&self) -> Bound<&i64> {
        match self {
            Split::Lt(_) => Bound::Unbounded,
            Split::Gt(t) => Bound::Excluded(t),
        }
    }

    fn end_bound(&self) -> Bound<&i64> {
        match self {
            Split::Lt(t) => Bound::Excluded(t),
            Split::Gt(_) => Bound::Unbounded,
        }
    }
}
fn nconst(n: bool) -> i64 {
    if n { -1 } else { 1 }
}
fn split_bound(range: Range<i64>, lt: i64) -> (Option<Range<i64>>, Option<Range<i64>>) {
    let Range { start, end } = range;
    match (start <= lt, lt < end) {
        (true, true) => (Some(start..lt), Some(lt..end)),
        (true, false) => (Some(range), None),
        (false, true) => (None, Some(range)),
        (false, false) => unreachable!(),
    }
}
impl Op {
    fn parse(line: &str) -> Option<(Self, Option<Split>)> {
        let rhs = line.strip_prefix("acc = ")?;
        let (sum, cond) = match rhs.split_once(" if acc ") {
            Some((sum, cond)) => (sum, Some(cond)),
            None => (rhs, None)
        };

        let split = cond.map(|s| {
            let (op, y) = s.split_once(' ').unwrap();
            let y = y.parse().unwrap();
            match op == ">" {
                true =>  Split::Gt(y),
                false => Split::Lt(y),
            }
        });
        
        let (negate, add) = if let Some(xs) = sum.strip_prefix("acc + ") {
            (false, xs.parse().unwrap())
        } else {
            let xs = sum.strip_suffix(" - acc")?;
            (true, xs.parse().unwrap())
        };

        Some((Self { negate, add }, split))
    }

    fn apply(self, acc: i64) -> i64 {
        let Self { negate, add } = self;
        nconst(negate) * acc + add
    }
    fn apply_range(self, range: Range<i64>) -> Range<i64> {
        let Range { start, end } = range;
        let start = self.apply(start);
        let end = self.apply(end);

        // start <= X < end
        // start >= X > end
        // end + 1 <= X < start + 1
        match self.negate {
            true => (end + 1)..(start + 1),
            false => start..end
        }
    }
}

fn add_to_counter(map: &mut BTreeMap<(i64, i64), usize>, key: Range<i64>, count: usize) {
    let Range { start, end } = key;
    *map.entry((start, end)).or_default() += count;
}
fn apply_many(ops: &[(Op, Option<Split>)], start: i64) -> i64 {
    ops.iter().fold(start, |acc, (o, mr)| match mr.is_none_or(|r| r.contains(&acc)) {
        true => o.apply(acc),
        false => acc
    })
}
fn soln(input: &str) {
    let ops: Vec<_> = input.lines().map(|s| Op::parse(s).unwrap()).collect();
    println!("pt1: {}", apply_many(&ops, 2026));

    let mut ranged_ops = BTreeMap::from_iter([((MIN, MAX), 1)]);
    for &(o, r) in &ops {
        match r {
            None => {
                std::mem::take(&mut ranged_ops)
                    .into_iter()
                    .map(|((l, r), c)| (o.apply_range(l..r), c))
                    .for_each(|(key, count)| add_to_counter(&mut ranged_ops, key, count));
            },
            Some(spl) => {
                let (flip, y) = spl.parse();
                for ((l, r), ct) in std::mem::take(&mut ranged_ops) {
                    let bounds = split_bound(l..r, y);
                    let (apply, dnapply) = match flip {
                        true => (bounds.1, bounds.0),
                        false => bounds
                    };

                    if let Some(apply) = apply {
                        add_to_counter(&mut ranged_ops, o.apply_range(apply), ct);
                    }
                    if let Some(dnapply) = dnapply {
                        add_to_counter(&mut ranged_ops, dnapply, ct);
                    }
                }
            }
        }

        ranged_ops.retain(|&(l, r), _| !(l..r).is_empty());
    }

    let total: usize = ranged_ops.into_iter()
        .filter_map(|((l, r), v)| (l..r).contains(&2026).then_some(v))
        .sum();
    println!("pt2: {total:?}");
}