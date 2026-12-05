#![expect(
    clippy::cast_possible_truncation,
    clippy::cast_sign_loss,
    clippy::cast_possible_wrap,
    reason = "yolo"
)]
use aocd::prelude::*;

#[aocd(2026, 2)]
fn main() {
    let residuals: Vec<i64> = input!()
        .trim()
        .chars()
        .map(|c| "roygbv".find(c).unwrap() as i64)
        .collect();

    submit!(1, walk(&residuals));
    submit!(2, walk_longest(&residuals));
}

fn walk(residuals: &[i64]) -> i64 {
    residuals.iter().fold(0, |p, &r| p + step(p, r))
}

/// Given position p, return the step x in 1..=6 such that p + x = r (mod 6).
///
/// Let y = x + 1, in order to enforce x > 0. Then we can write:
///
///   p + x = r (mod 6)
///   p + (y + 1) = r (mod 6)
///   y = r - p - 1 (mod 6)
///   => x = (r - p - 1) mod 6  + 1
fn step(p: i64, r: i64) -> i64 {
    (r - p - 1).rem_euclid(6) + 1
}

fn walk_longest(residuals: &[i64]) -> i64 {
    let mut counts = [0usize; 6];
    for &r in residuals {
        counts[r as usize] += 1;
    }

    let mut p = 0;
    for _ in residuals {
        // Pick the largest step x such that p+x lands on a residual we haven't exhausted yet.
        let x = (1..=6)
            .rev()
            .find(|&x| counts[((p + x) % 6) as usize] > 0)
            .unwrap();
        counts[((p + x) % 6) as usize] -= 1;
        p += x;
    }
    p
}
