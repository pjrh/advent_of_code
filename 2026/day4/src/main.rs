use std::fs;
use std::time::{Instant};

fn main() {
    println!("i love my dad");
    let start = Instant::now();

    let input = fs::read_to_string("inputs/day4.txt").unwrap();

    let instruction_count: usize = input
        .lines()
        .map(|line| instructions_needed(line))
        .sum();

    println!("Part 1 ans: {}", instruction_count);

    let big_barcode: String = input.chars().filter(|&x| x != '\n').collect();
    println!("Part 2 ans: {}", instructions_needed(&big_barcode));

    let total_time = start.elapsed();
    println!("Total time: {:?}", total_time);
}

fn instructions_needed(barcode: &str) -> usize {
    'rep_length: for s in 1..=barcode.len() {
        for start_char in 0..=s {
            // creates iterator which is every sth character starting at start_char
            let mut char_to_check = barcode
                .chars()
                .skip(start_char)
                .step_by(s)
                .filter(|&x| x != '?');

            // check if all the chars are the same or if it is empty (i.e. was all ?)
            let same: bool = match char_to_check.next() {
                Some(first) => char_to_check.all(|item| item == first),
                None => true,
            };

            // if not all the same then move onto next s to check
            // or return if we've checked all the start_chars for
            // length of s
            if !same {
                continue 'rep_length;
            } else if start_char == s {
                //println!("{}", s);
                return s;
            }
        }
    }
    unreachable!();
}
