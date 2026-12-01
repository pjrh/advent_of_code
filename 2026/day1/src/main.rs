use std::fs;
use counter::Counter;

fn main() {
    let input = fs::read_to_string("inputs/day1.txt").unwrap();

    let counts = input.lines().collect::<Counter<_>>();
    let most_common= counts.k_most_common_ordered(3);

    let ans1: u32 = most_common.iter().map(|elem| elem.0.parse::<u32>().unwrap()).product();
    println!("Part 1 ans: {}", ans1); 

    let least_common= counts.most_common_ordered();

    let ans2: u32 = least_common.iter().rev().take(3).map(|elem| elem.0.parse::<u32>().unwrap()).product();
    println!("Part 2 ans: {}", ans2); 
}