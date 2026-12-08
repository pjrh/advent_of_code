use std::fs;
use std::time::Instant;
//use itertools::Itertools;
use std::collections::HashMap;
use std::collections::VecDeque;
use std::ops::{Add, Sub};
use std::vec;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
struct Point {
    x: i32,
    y: i32,
}

impl Add for Point {
    type Output = Point;
    fn add(self, o: Point) -> Point {
        Point {
            x: self.x + o.x,
            y: self.y + o.y,
        }
    }
}

impl Sub for Point {
    type Output = Point;
    fn sub(self, o: Point) -> Point {
        Point {
            x: self.x - o.x,
            y: self.y - o.y,
        }
    }
}

impl Point {
    const fn new(x: i32, y: i32) -> Self {
        Point { x, y }
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
struct Instruction {
    text: String,
    about: String,
    command: String,
    depends_on: Vec<String>,
    point: Option<Point>,
}

impl Instruction {
    fn new(text: String) -> Self {
        let mut command: String = String::new();
        let mut depends_on: Vec<String> = Vec::new();
        let mut point: Option<Point> = None;

        let about = text.split(' ').next().unwrap().to_string();

        if text.contains("at") {
            command = "set".to_string();
            depends_on = Vec::new();
            let mut coords = text.split(' ').last().unwrap().split(',');
            point = Some(Point::new(
                coords.next().unwrap().parse::<i32>().unwrap(),
                coords.next().unwrap().parse::<i32>().unwrap(),
            ));
        } else if text.contains("from") {
            command = "from".to_string();
            let s = text.split(' ').rev().next().unwrap().to_string();
            depends_on = vec![s];
            let mut coords = text.split(' ').skip(2).next().unwrap().split(',');
            point = Some(Point::new(
                coords.next().unwrap().parse::<i32>().unwrap(),
                coords.next().unwrap().parse::<i32>().unwrap(),
            ));
        } else if text.contains("between") {
            command = "bet".to_string();
            let mut s_iter = text.split(' ').rev();
            let s1 = s_iter.next().unwrap().to_string();
            let s2 = s_iter.skip(1).next().unwrap().to_string();
            depends_on = vec![s1, s2];
        } else {
            unreachable!()
        }

        Instruction {
            text,
            about,
            command,
            depends_on,
            point,
        }
    }
}

fn main() {
    let start = Instant::now();
    let input = fs::read_to_string("inputs/day7.txt").unwrap();

    let mut instructions: HashMap<String, Instruction> = HashMap::new();

    for line in input.lines() {
        let new_instruction = Instruction::new(line.to_string());
        //println!("{:?}", new_instruction);
        instructions.insert(new_instruction.about.clone(), new_instruction.clone());
    }

    let mut check_queue: VecDeque<String> = VecDeque::from(["SHOVEL".to_string()]);
    let mut follow_queue: VecDeque<String> = VecDeque::new();

    let mut cur_place: String = "SHOVEL".to_string();
    follow_queue.push_back(cur_place.to_string());
    while check_queue.len() > 0 {
        let next_place = instructions.get(&cur_place).unwrap().depends_on.clone();
        next_place.iter().for_each(|place| {
            check_queue.push_front(place.to_string());
            follow_queue.push_front(place.to_string());
        });
        cur_place = check_queue.pop_front().unwrap();
    }

    let mut locations: HashMap<String, Point> = HashMap::new();
    while follow_queue.len() > 0 {
        cur_place = follow_queue.pop_front().unwrap();

        let cur_instruction = instructions.get(&cur_place).unwrap();

        if cur_instruction.command == "set" {
            locations.insert(cur_place, cur_instruction.point.unwrap());
        } else if cur_instruction.command == "from" {
            locations.insert(
                cur_place,
                *locations.get(&cur_instruction.depends_on[0]).unwrap() + cur_instruction.point.unwrap(),
            );
        } else if cur_instruction.command == "bet" {
            let point_sum =
                *locations.get(&cur_instruction.depends_on[0]).unwrap() + *locations.get(&cur_instruction.depends_on[1]).unwrap();
            locations.insert(cur_place, Point::new(point_sum.x / 2, point_sum.y / 2));
        } else {
            println!("{:?}", cur_instruction);
            unreachable!();
        }
    }

    println!("Part 1 ans: {:?}", locations.get("SHOVEL").unwrap());

    let total_time = start.elapsed();
    println!("Total time: {:?}", total_time);
}
