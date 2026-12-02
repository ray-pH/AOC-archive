pub fn positive_mod(a: isize, b: isize) -> isize {
    (a % b + b) % b
}