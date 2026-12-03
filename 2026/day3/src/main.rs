use std::fs;
use std::cmp::min;
use std::time::{Instant};
use std::collections::HashMap;

fn main() {
    let start = Instant::now();
    let input = fs::read_to_string("inputs/day3.txt").unwrap();

    // Use hashmap instead
    //let mut points: Vec<(u32, u32)> = Vec::new();
    let mut points_hash: HashMap<(u32, u32), char> = HashMap::new();

    let mut n_col: u32 = 1;
    let mut n_row: u32 = 1;

    for c in input.chars() {
        if c == '\n' {
            n_row += 1;
            n_col = 1;
        } else if c == '#' {
            //points.push((n_row, n_col));
            points_hash.insert((n_row, n_col), '#');
            n_col += 1;
        } else {
            // don't need this because we can handle the default
            //points_hash.insert((n_row, n_col), '.');
            n_col += 1;
        }
    }

    let input_process_time = start.elapsed();

    let mut p1_squares: u32 = 0;
    for p in points_hash.keys() {
        for d in 1..=min(n_col-p.0, n_col-p.1) {
            //let found: bool = points.contains(&(p.0 + d, p.1))
            //    && points.contains(&(p.0, p.1 + d))
            //    && points.contains(&(p.0 + d, p.1 + d));

            let found: bool = *points_hash.get(&(p.0 + d, p.1)).unwrap_or(&'.') == '#'
                && *points_hash.get(&(p.0, p.1 + d)).unwrap_or(&'.') == '#'
                && *points_hash.get(&(p.0 + d, p.1 + d)).unwrap_or(&'.') == '#';

            if found {
                p1_squares += 1;
            }
        }
    }

    let p1_time = start.elapsed();
    println!("Part 1 ans: {}", p1_squares);

    // would have been much more efficient to check the input for '#'
    // at the location each time, rather than searching through all 
    // the points for the one you want each time - nevermind
    let mut p2_squares: u32 = 0;
    for p in points_hash.keys() {
        for d1 in 1..=min(n_col-p.0, n_col-p.1) {
            for d2 in 0..=min(p.0 - 1, n_col-p.1-d1) {
                    //let found: bool = points.contains(&(p.0 + d1, p.1 + d2))
                    //    && points.contains(&(p.0 + d1 - d2, p.1 + d1 + d2))
                    //    && points.contains(&(p.0 - d2, p.1 + d1));

                    let found: bool = *points_hash.get(&(p.0 + d1, p.1 + d2)).unwrap_or(&'.') == '#'
                        && *points_hash.get(&(p.0 + d1 - d2, p.1 + d1 + d2)).unwrap_or(&'.') == '#'
                        && *points_hash.get(&(p.0 - d2, p.1 + d1)).unwrap_or(&'.') == '#';

                    if found {
                        p2_squares += 1;
                    }
            }
        }
    }

    let p2_time = start.elapsed();
    println!("Part 1 ans: {}", p2_squares);

    let total_time = start.elapsed();
    println!("Input process time: {:?}", input_process_time);
    println!("Part 1 time: {:?}", p1_time - input_process_time);
    println!("Part 2 time: {:?}", p2_time - p1_time - input_process_time);
    println!("Total time: {:?}", total_time);
}
