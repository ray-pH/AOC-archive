pub fn part1(input: &str) -> String {
    let mut total = 0;
    let vec = parse_input(input);
    return format!("{}", total);
}

// fn get_next_invalid_id_half(num: isize) -> isize {
//     // let count = digit_count(num);
//     // if count % 2 == 0 {
//     // } else {
//     //     10isize.pow(count as u32 / 2)
//     // }
// }

fn digit_count(num: isize) -> isize {
    num.ilog10() as isize + 1
}

fn parse_input(input: &str) -> Vec<(isize, isize)> {
    let ranges = input.split(',').collect::<Vec<&str>>();
    return ranges.iter().map(|range| {
        let parts = range.split('-').collect::<Vec<&str>>();
        let start = parts[0].parse::<isize>().unwrap();
        let end = parts[1].parse::<isize>().unwrap();
        (start, end)
    }).collect();
}