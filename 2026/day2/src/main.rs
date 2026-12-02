use std::fs;
use counter::Counter;

fn main() {
    let input = fs::read_to_string("inputs/day2.txt").unwrap();

    let input3: Vec<i32> = std::iter::once('r') // start at r
    .chain(input.chars())
    .map(|s| match s {
        'r' => 1,
        'o' => 2,
        'y' => 3,
        'g' => 4,
        'b' => 5,
        'v' => 6,
        _ => 0
    })
    .collect();

    
    let dist_vec: Vec<i32> = input3
    .windows(2)
    .map(|w| {
        let mut d = w[1] - w[0];
        if d <= 0 {d = 6 + d};
        d
    })
    .collect();

    let ans1: i32 = dist_vec.iter().sum();

    println!("Part 1: {}", ans1);


    let counts = input.chars().collect::<Counter<_>>();
    let dist_p2: usize = counts
    .iter()
    // because the input has at least one of each character then
    // we can just assume it goes 6 spaces for each character, less
    // one for the move to the next character
    .map(|c| {6*c.1 - 1})
    .sum();

    println!("Part 2: {}", dist_p2);

    // alternatively, an even quicker way for part 2:
    println!("Part 2 quicker: {}", input.len() * 6 - 5);

}

