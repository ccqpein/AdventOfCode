use itertools::*;
use std::collections::HashSet;

use tools::*;

fn check_one_col<'a>(col: impl Iterator<Item = &'a char>) -> bool {
    let mut ss = col.collect::<HashSet<_>>();
    ss.remove(&'?');
    if ss.len() >= 2 {
        return false;
    }
    true
}

fn check(l: &str) -> usize {
    let count = l.len();
    let cc = l.chars();
    'zz: for i in 1..count {
        let cl = cc
            .clone()
            .chunks(i)
            .into_iter()
            .map(|c| c.collect_vec())
            .collect::<Vec<_>>();

        for j in 0..cl[0].len() {
            if !check_one_col(cl.iter().filter_map(|a| a.get(j))) {
                continue 'zz;
            }
        }

        return i;
    }
    count
}

fn day4(input: &[String]) -> usize {
    input.iter().map(|l| check(l)).sum()
}

fn main() {
    let input = read_file_by_line("../inputs/day4.input");
    //let input = read_file_by_line("../inputs/day4_demo.input");

    println!("day4 {}", day4(&input));
    println!("day4 2: {}", day4(&[input.concat()]));
}
