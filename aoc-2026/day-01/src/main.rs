use itertools::Itertools;

use aocd::prelude::*;

#[aocd(2026, 1)]
fn main() {
    let ids: Vec<u64> = input!()
        .lines()
        .map(|l| l.parse().unwrap())
        .counts()
        .into_iter()
        .sorted_by_key(|&(_, count)| count)
        .map(|(id, _)| id)
        .collect();
    let [a, b, c] = ids.split_last_chunk().unwrap().1;
    submit!(1, a * b * c);
    let [a, b, c] = ids.split_first_chunk().unwrap().0;
    submit!(2, a * b * c);
}
