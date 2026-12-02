use crate::utils::positive_mod;

pub fn part1(input: &str) -> String {
    let vec = parse_input(input);
    let mut pos = 50;
    let mut zero_count = 0;
    for val in vec {
        pos += val;
        pos = positive_mod(pos, 100);
        if pos == 0 {
            zero_count += 1;
        }
    }
    return format!("{}", zero_count);
}

pub fn part2(input: &str) -> String {
    let vec = parse_input(input);
    let mut pos = 50;
    let mut zero_count = 0;
    for val in vec {
        pos += val;
        if pos >= 100 {
            zero_count += pos / 100;
        }
        if pos < 0 {
            zero_count -= (pos / 100) - 1;
        }
        pos = positive_mod(pos, 100);
    }
    return format!("{}", zero_count);
}

fn parse_input(input: &str) -> Vec<isize> {
    let mut vec = Vec::new();
    for line in input.lines() {
        if line.starts_with('L') {
            let remaining = line.trim_start_matches('L');
            vec.push(-remaining.parse::<isize>().unwrap());
        } else if line.starts_with('R') {
            let remaining = line.trim_start_matches('R');
            vec.push(remaining.parse::<isize>().unwrap());
        }
    }
    return vec;
}