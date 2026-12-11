use num_bigint::BigUint;
use num_traits::Zero;
use num_traits::ops::euclid::Euclid;
use std::fs;
use std::time::Instant;

fn first_n_digits(num: &BigUint, n: u32) -> BigUint {
    num / (BigUint::ONE * 10u32).pow(num_digits(num) - n)
}

fn num_digits(n: &BigUint) -> u32 {
    let mut count = 0;
    let mut n_reduced = n.clone();
    while n_reduced >= BigUint::from(10u32) {
        n_reduced /= BigUint::from(10u32);
        count += 1;
    }
    count + 1
}

fn concat_digits(num1: &BigUint, num2: &BigUint) -> BigUint {
    num1 * (BigUint::from(10u32)).pow(num_digits(num2)) + num2
}

fn reverse_num(num: &BigUint) -> BigUint {
    let ten = BigUint::from(10u32);
    let mut n = num.clone();
    let mut output = BigUint::zero();

    while !n.is_zero() {
        let (q, r) = n.div_rem_euclid(&ten);
        output = output * &ten + r;
        n = q;
    }

    output
}

fn remove_first_digits(num: &BigUint, n: u32) -> BigUint {
    num.rem_euclid(&BigUint::from(10u32).pow(num_digits(&num) - n))
}

fn main() {
    let start = Instant::now();
    let input = fs::read_to_string("inputs/day8.txt").unwrap();

    let binding = input.replace(": ", ":");
    let parts: Vec<&str> = binding.split([':', '\n']).collect();

    let seed = parts[1];
    let password_start: u64 = parts[3].parse::<u64>().unwrap() + 100000000000000u64;
    let password_start: u64 = 13438;
    let password_len: u64 = parts[5].parse().unwrap();

    let mut extended_seed = BigUint::ZERO;
    for n in 1..=seed.len() {
        extended_seed =
            extended_seed + BigUint::from(n) * BigUint::from(10u32).pow(n.try_into().unwrap());
    }
    extended_seed = reverse_num(&extended_seed);
    println!("{}", extended_seed);
    

    let mut extended_seed_len: u64 = seed.len().try_into().unwrap();
    let mut n: u32 = 1;
    while extended_seed_len - TryInto::<u64>::try_into(n).unwrap() < password_start + password_len {
        extended_seed = concat_digits(
            &extended_seed,
            &reverse_num(&first_n_digits(&extended_seed, n)),
        );

        extended_seed = remove_first_digits(&extended_seed, 1);
        //println!("{} {}", n, extended_seed);
        println!(
            "Loop iteration: {} From: {}-{} To: {}-{}",
            n,
            n,
            2 * n - 1,
            extended_seed_len - TryInto::<u64>::try_into(n).unwrap(),
            extended_seed_len - 1
        );
        n += 1;
        extended_seed_len += TryInto::<u64>::try_into(n).unwrap();
    }

    // let test = BigUint::from(12345u32);
    // let test2 = BigUint::from(1234u32);

    // println!("Test: {:?}", test);
    // println!("Part 1 ans: {:?}", reverse_num(&test));
    // println!("remove: {:?}", remove_first_digits(&test, 2));
    // println!("Part 1 ans: {:?}", num_digits(&test));
    // println!("n digits: {:?}", first_n_digits(&test, 1u32));
    // println!("Part 1 ans: {:?}", concat_digits(&test, &test2));

    let p1_ans_num = first_n_digits(
        &remove_first_digits(&extended_seed, TryInto::<u32>::try_into(password_start).unwrap() - n),
        password_len.try_into().unwrap(),
    );
    let p1_ans = p1_ans_num.to_string();

    let password: String = p1_ans
        .chars()
        .map(|c| {
            seed.chars()
                .nth(c.to_string().parse::<usize>().unwrap()-1)
                .unwrap()
        })
        .collect::<String>();

    println!("Part 1 ans: {:?}", password);

    //  println!("Part 1 ans: {:?}", seed);
    //  println!("Part 1 ans: {:?}", password_start);
    //  println!("Part 1 ans: {:?}", password_len);

    let total_time = start.elapsed();
    println!("Total time: {:?}", total_time);
}
