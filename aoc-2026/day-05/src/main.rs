use std::collections::HashSet;

use aocd::prelude::*;

#[aocd(2026, 5)]
fn main() {
    let input = input!();
    println!("{input}");

    let Ok(buttons) = input!()
        .split_whitespace()
        .map(str::parse::<Button>)
        .collect::<Result<Vec<_>, !>>();

    submit!(1, solve_p1(&buttons));
    submit!(2, solve_p2(&buttons));
}

fn solve_p1(buttons: &[Button]) -> u64 {
    fn dfs(unique: &mut HashSet<u64>, buttons: &[Button], m: Microwave, left: usize) {
        unique.insert(m.0);
        if left > 0 {
            for b in buttons {
                dfs(unique, buttons, m.press(*b), left - 1);
            }
        }
    }
    let mut unique = HashSet::new();
    dfs(&mut unique, buttons, Microwave(0), 3);
    unique.iter().sum::<u64>()
}

fn solve_p2(buttons: &[Button]) -> u64 {
    let mut unique = HashSet::new();
    let mut queue = vec![Microwave(0)];
    while let Some(m) = queue.pop() {
        if m.0 <= 9999 && unique.insert(m.0) {
            for b in buttons {
                queue.push(m.press(*b));
            }
        }
    }
    unique.iter().sum::<u64>()
}

#[derive(Clone, Copy)]
struct Microwave(u64);

impl Microwave {
    fn press(self, button: Button) -> Self {
        Self(match button {
            Button::Append(a) => self.0 * 10 + u64::from(a),
            Button::Multiply(a) => self.0 * u64::from(a),
            Button::Divide(a) => self.0 / u64::from(a),
            Button::Replace(a, b) => self
                .0
                .to_string()
                .replace(
                    (a + b'0') as char,
                    std::str::from_utf8(&[b + b'0']).unwrap(),
                )
                .parse()
                .unwrap(),
            Button::Octal => format!("{:o}", self.0).parse().unwrap(),
            Button::Backspace => self.0 / 10,
        })
    }
}

#[derive(Debug, Clone, Copy)]
enum Button {
    Append(u8),
    Multiply(u8),
    Divide(u8),
    Replace(u8, u8),
    Octal,
    Backspace,
}

impl std::str::FromStr for Button {
    type Err = !;

    fn from_str(s: &str) -> Result<Self, Self::Err> {
        let s = s.strip_prefix('[').unwrap().strip_suffix(']').unwrap();
        let (first, rest) = s.split_at(1);
        Ok(match first.as_bytes()[0] {
            b'*' => Button::Multiply(rest.parse().unwrap()),
            b'/' => Button::Divide(rest.parse().unwrap()),
            b'b' => Button::Backspace,
            b'o' => Button::Octal,
            _ if rest.is_empty() => Button::Append(first.parse().unwrap()),
            a => Button::Replace(a - b'0', rest[2..].parse().unwrap()),
        })
    }
}
