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


    // There is a loop round of six for every move
    // less one for each transition to the next colour
    // even if a colour is missing because it just counts
    // zero loops. However once it gets to the furthest
    // colour it stops so find the number of hops to the
    // furthest colour to subtract from the total number
    // of colours * 6.
    let hops_to_end = if input.contains('o') {5}
    else if input.contains('y') {4}
    else if input.contains('g') {3}
    else if input.contains('b') {2}
    else if input.contains('v') {1}
    else {0};

    println!("Part 2: {}", input.len() * 6 - hops_to_end);

}

