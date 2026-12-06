use std::collections::HashSet;

use aocd::prelude::*;
use num_complex::Complex;

type Coord = Complex<i32>;

#[aocd(2026, 3)]
fn main() {
    let trees: HashSet<Coord> = input!()
        .lines()
        .enumerate()
        .flat_map(|(row, line)| {
            line.char_indices().filter(|&(_, c)| c == '#').map(
                #[expect(clippy::cast_possible_wrap, clippy::cast_possible_truncation)]
                move |(col, _)| Coord::new(col as i32, row as i32),
            )
        })
        .collect();

    let (mut part_1, mut part_2) = (0, 0);
    for &p in &trees {
        for &q in &trees {
            let e1 = q - p;
            // Exactly one (corner, edge) pair per square has its edge in this quadrant.
            if e1.re <= 0 || e1.im < 0 {
                continue;
            }
            let e2 = e1 * Coord::new(0, -1);
            if trees.contains(&(p + e2)) && trees.contains(&(q + e2)) {
                part_2 += 1;
                if e1.im == 0 {
                    part_1 += 1;
                }
            }
        }
    }

    submit!(1, part_1);
    submit!(2, part_2);
}
