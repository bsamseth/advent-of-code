use std::io::Write;

use aocd::prelude::*;

#[aocd(2026, 4)]
fn main() {
    let input = input!();
    let mut total = 0;
    for line in input.lines() {
        print!("{line}");
        std::io::stdout().flush().unwrap();
        let s = solve(line);
        total += s;
        println!(" -> {s}");
    }
    submit!(1, total);
}

fn solve(pattern: &str) -> usize {
    let mut need = [0u8; 6];
    for (i, color) in b"roygbv".iter().enumerate() {
        if pattern.as_bytes().contains(color) {
            need[i] += 1;
        }
    }
    let n_unique = need.iter().filter(|c| **c > 0).count();
    let need: Vec<u8> = need
        .iter()
        .enumerate()
        .filter(|(_, c)| **c > 0)
        .map(|(i, _)| b"roygbv"[i])
        .collect();

    if need.is_empty() {
        return 1;
    }

    let mut barcode = [0u8; 12];
    let barcode = &mut barcode[..pattern.len()];
    barcode.copy_from_slice(pattern.as_bytes());

    let questions: Vec<usize> = pattern
        .as_bytes()
        .iter()
        .enumerate()
        .filter_map(|(i, c)| if *c == b'?' { Some(i) } else { None })
        .collect();

    if questions.is_empty() {
        return shortest_rep_unit(pattern.as_bytes());
    }

    let mut question_choice_idx = vec![0; questions.len()];

    let mut best_cost = usize::MAX;
    let end = questions.len() - 1;
    loop {
        for (question_idx, question_choice) in questions.iter().zip(question_choice_idx.iter()) {
            barcode[*question_idx] = need[*question_choice];
        }

        let cost = shortest_rep_unit(barcode);
        if cost == 1 {
            return 1;
        }
        best_cost = best_cost.min(cost);

        question_choice_idx[end] = (question_choice_idx[end] + 1) % need.len();
        let mut p = end;
        while question_choice_idx[p] == 0 && p > 0 {
            p -= 1;
            question_choice_idx[p] = (question_choice_idx[p] + 1) % need.len();
        }

        if question_choice_idx.iter().all(|i| *i == 0) {
            return best_cost;
        }
    }
}

fn shortest_rep_unit(s: &[u8]) -> usize {
    'outer: for prefix_len in 1..s.len() {
        let prefix = &s[..prefix_len];
        let mut offset = prefix_len;
        while offset < s.len() {
            let rest = &s[offset..];
            if !rest.starts_with(&prefix[..prefix_len.min(rest.len())]) {
                continue 'outer;
            }
            offset += prefix_len;
        }
        return prefix_len;
    }
    s.len()
}

#[cfg(test)]
mod tests {

    use super::*;

    #[test]
    fn sru() {
        assert_eq!(5, shortest_rep_unit(b"ababc"));
        assert_eq!(3, shortest_rep_unit(b"abcabcabcab"));
        assert_eq!(1, shortest_rep_unit(b"aaaaaaaaaaa"));
        assert_eq!(2, shortest_rep_unit(b"ababababa"));
    }
}
