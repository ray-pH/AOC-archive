pub fn part1(input: &str) -> String {
    let vec = parse_input(input);
    let max_jolts = vec.iter().map(|vec| max_jolt(vec)).collect::<Vec<usize>>();
    let total = max_jolts.iter().sum::<usize>();
    return format!("{}", total);
}

fn max_jolt(vec: &Vec<usize>) -> usize {
    let init_iter = vec.iter().take(vec.len() - 1);
    let max = init_iter.clone().max().unwrap();
    let id_of_max = init_iter.clone().position(|x| x == max).unwrap();
    
    let next_iter = vec.iter().skip(id_of_max + 1);
    let next_max = next_iter.max().unwrap();
    return max*10 + next_max;
}

fn max_jolt2(vec: &[usize]) -> usize {
    let mut 
    for i in 0..vec.len() {
    }
}

fn parse_input(input: &str) -> Vec<Vec<usize>> {
    let lines = input.lines().collect::<Vec<&str>>();
    return lines.iter().map(|line| {
        let mut vec = Vec::new();
        for c in line.chars() {
            vec.push(c as usize - '0' as usize);
        }
        vec
    }).collect();
}