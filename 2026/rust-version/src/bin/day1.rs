use itertools::Itertools;
use tools::*;

fn day1(input: &[String], part2: bool) -> u64 {
    let freq = input
        .into_iter()
        .map(|x| x.parse::<u64>().unwrap())
        .counts();

    freq.iter()
        .sorted_by(|a, b| {
            if part2 {
                Ord::cmp(a.1, b.1)
            } else {
                Ord::cmp(b.1, a.1)
            }
        })
        .take(3)
        .map(|a| a.0)
        .product()
    //dbg!(aa);
    //0
}

fn main() {
    let input = read_file_by_line("../inputs/day1.input");
    //let input = read_file_by_line("../inputs/day1_demo.input");
    println!("day1: {}", day1(&input, false));
    println!("day1: {}", day1(&input, true));
}
