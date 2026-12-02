use std::collections::HashSet;

use itertools::Itertools;
use tools::read_file_by_line;

static PATH: [char; 6] = ['r', 'o', 'y', 'g', 'b', 'v'];
static DOUBLE_PATH: [char; 12] = ['r', 'o', 'y', 'g', 'b', 'v', 'r', 'o', 'y', 'g', 'b', 'v'];

fn distance(from: &char, to: &char) -> usize {
    let mut find_from = None;
    for (ind, c) in DOUBLE_PATH.iter().enumerate() {
        if c == from {
            if find_from.is_none() {
                find_from = Some(ind);
                continue;
            }
        }

        if c == to && find_from.is_some() {
            return ind - find_from.unwrap();
        }
    }
    0
}

fn day2(input: impl Iterator<Item = char>) -> usize {
    input
        .fold(('r', 0), |acc, x| (x, acc.1 + distance(&acc.0, &x)))
        .1
}

fn day2_2(input: impl Iterator<Item = char>) -> usize {
    let mut rest_path_set = PATH.iter().collect::<HashSet<&char>>();
    let path_counts = input.counts();

    let mut this = 'r';
    //let mut cache = vec![]; // for debugging
    let mut res = 6 * (path_counts.get(&'r').unwrap());
    rest_path_set.remove(&'r');

    loop {
        if rest_path_set.len() == 0 {
            break;
        }
        let next = rest_path_set
            .iter()
            .map(|c| (*c, distance(&this, c)))
            .max_by(|x, y| x.1.cmp(&y.1))
            .unwrap();

        if path_counts.get(&next.0).is_none() {
            rest_path_set.remove(&next.0);
            continue;
        }
        //cache.push(next.0);
        res += distance(&this, &next.0) + 6 * (path_counts.get(&next.0).unwrap() - 1);
        rest_path_set.remove(&next.0);
        this = *next.0
    }

    //dbg!(cache);
    res
}

fn main() {
    let input = read_file_by_line("../inputs/day2.input");

    println!("day2 1: {}", day2(input[0].chars()));
    //println!("day2 2: {}", day2_2("groovyyoyo".chars()));
    println!("day2 2: {}", day2_2(input[0].chars()));
}
