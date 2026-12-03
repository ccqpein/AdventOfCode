use tools::*;

fn squarep(m: &Map<char>, coop1: (usize, usize), coop2: (usize, usize)) -> bool {
    if coop2.1 <= coop1.1 {
        return false;
    }

    let offset0 = match coop2.0.checked_sub(coop1.0) {
        Some(x) => x,
        None => return false,
    };
    let offset1 = match coop2.1.checked_sub(coop1.1) {
        Some(x) => x,
        None => return false,
    };

    let c = (
        (coop2.0 + offset1),
        match coop2.1.checked_sub(offset0) {
            Some(x) => x,
            None => return false,
        },
    );
    let d = (
        match c.0.checked_sub(offset0) {
            Some(x) => x,
            None => return false,
        },
        match c.1.checked_sub(offset1) {
            Some(x) => x,
            None => return false,
        },
    );

    match (m.get(c), m.get(d)) {
        (None, None) => false,
        (None, Some(_)) => false,
        (Some(_), None) => false,
        (Some(cc), Some(dd)) => cc == dd && *dd == '#',
    }
}

fn day3(m: &Map<char>, part2: bool) -> usize {
    let coops = m.get_coops_of_ele(&'#').collect::<Vec<_>>();
    let mut res = 0;
    for (ind, coop1) in coops.iter().enumerate() {
        for coop2 in &coops[ind..] {
            if !part2 {
                if coop1.0 != coop2.0 {
                    continue;
                }
            }
            if squarep(m, *coop1, *coop2) {
                res += 1
            }
        }
    }
    res
}

fn main() {
    let input = read_file_by_line("../inputs/day3.input");
    //let input = read_file_by_line("../inputs/day3_demo.input");
    let m = Map::from(
        input
            .into_iter()
            .map(|l| l.chars().collect::<Vec<_>>())
            .collect::<Vec<_>>(),
    );
    //dbg!(m.get_coops_of_ele(&'#').collect::<Vec<_>>());
    println!("day3 1: {}", day3(&m, false));
    println!("day3 2: {}", day3(&m, true));
}
