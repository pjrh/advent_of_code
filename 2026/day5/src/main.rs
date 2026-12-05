use itertools::Itertools;
use std::collections::HashSet;
use std::fs;
use std::time::Instant;

fn main() {
    let start = Instant::now();
    let input = fs::read_to_string("inputs/day5.txt").unwrap();

    let mut numbers_reached: HashSet<u32> = HashSet::new();
    let mut current_num: u32 = 0;

    (1..=3).for_each(|n: usize| {
        (1..=n)
            .map(|_| input.split(' ').collect::<Vec<_>>())
            .multi_cartesian_product()
            .for_each(|permutation: Vec<&str>| {
                //println!("{:?}", permutation);
                //current_num = buttons_press(permutation, 0);
                permutation.into_iter().for_each(|button| {
                    current_num = button_press(button, current_num);
                });
                //println!("{}", current_num);
                numbers_reached.insert(current_num);
            });
    });

    //println!("{:?}", numbers_reached);
    println!("Part 1 ans: {}", numbers_reached.into_iter().sum::<u32>());

    let mut numbers_reached2: HashSet<u32> = HashSet::new();
    numbers_reached2.insert(0);

    let mut old_len: usize = 0;
    while old_len != numbers_reached2.len() {
        old_len = numbers_reached2.len();
        numbers_reached2.clone().into_iter().for_each(|num| {
            input.split(' ').into_iter().for_each(|button| {
                numbers_reached2.insert(button_press(button, num));
            });
        })
    }

    println!("Part 2 ans: {}", numbers_reached2.into_iter().sum::<u32>());
    let total_time = start.elapsed();
    println!("Total time: {:?}", total_time);
}

// fn possible_values(available_buttons: Vec<&str>, current_num: u32, presses_left: usize) -> u32 {

//         available_buttons.combination(presses_left).for_each(|mut group| {
//         group.permutation().for_each(|permutation| {
//             println!("{:?}", permutation);
//             permutation.into_iter().for_each(|button| {
//                 return possible_values(available_buttons, button_press(button, current_num), presses_left - 1);
//             })

//         });
//     });

//     0

// }

fn button_press(button: &str, current_num: u32) -> u32 {
    let new_num: u32 = match button {
        "[6]" => current_num * 10 + 6,
        "[bksp]" => current_num / 10,
        "[*8]" => current_num * 8,
        "[9]" => current_num * 10 + 9,
        "[1->9]" => current_num
            .to_string()
            .replace('1', "9")
            .parse::<u32>()
            .unwrap(),
        "[0->4]" => current_num
            .to_string()
            .replace('0', "4")
            .parse::<u32>()
            .unwrap(),
        "[/3]" => current_num / 3,
        "[*9]" => current_num * 9,
        "[oct]" => format!("{:o}", current_num).parse::<u32>().unwrap(),
        "[/2]" => current_num / 2,
        &_ => unreachable!(),
    };

    if new_num > 9999 {
        return current_num;
    }

    new_num
}

// fn instructions_needed(barcode: &str) -> usize {

// }
