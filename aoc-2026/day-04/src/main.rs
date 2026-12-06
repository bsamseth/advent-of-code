use aocd::prelude::*;

#[aocd(2026, 4)]
fn main() {
    let input = input!();
    submit!(1, input.lines().map(solve).sum::<usize>());
    submit!(2, solve(&input.replace('\n', "")));
}

fn solve(pattern: &str) -> usize {
    (1..pattern.len())
        .find(|&length| solvable(pattern, length))
        .unwrap_or(pattern.len())
}

fn solvable(pattern: &str, length: usize) -> bool {
    assert!((1..pattern.len()).contains(&length));
    (0..length).all(|k| {
        pattern
            .chars()
            .skip(k)
            .step_by(length)
            .fold(color_to_bitmap('?'), |mask, c| mask & color_to_bitmap(c))
            != 0
    })
}
/// Convert a color or '?' to a bitmap.
///
/// ```text
/// r = 0b000_001
/// o = 0b000_010
/// y = 0b000_100
/// g = 0b001_000
/// b = 0b010_000
/// v = 0b100_000
/// ? = 0b111_111
/// ```
fn color_to_bitmap(color: char) -> u8 {
    "roygbv".find(color).map_or(0b111_111, |i| 1 << i)
}
