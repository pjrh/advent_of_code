use std::fs;
use std::time::Instant;
//use itertools::Itertools;
use std::collections::HashMap;
use std::ops::{Add, Sub};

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
struct GridPoint {
    trace: char,
    coords: Point,
    cost: i64,
}

fn cost_calc(trace: char, coords: Point) -> i64 {
    let trace_cost: i64 = match trace {
        '|' => 2,
        '-' => 3,
        'F' => 5,
        '7' => 7,
        'L' => 11,
        'J' => 13,
        _ => 0,
    };

    let position_cost: i64 = 1i64 + TryInto::<i64>::try_into(coords.y).unwrap() - 1 + 1000 * (TryInto::<i64>::try_into(coords.x).unwrap() - 1i64);

    trace_cost * position_cost
}

impl GridPoint {
    fn new(trace: char, coords: Point) -> Self {
        let cost = cost_calc(trace, coords);
        GridPoint {
            trace,
            coords,
            cost,
        }
    }
}

impl GridPoint {
    fn update(&mut self, new_trace: char) {
        let new_cost = cost_calc(new_trace, self.coords);
        self.trace = new_trace;
        self.cost = new_cost;
    }
}

fn main() {
    let start = Instant::now();
    let input = fs::read_to_string("inputs/day9_example.txt").unwrap();

    let mut grid: HashMap<Point, GridPoint> = HashMap::new();
    let mut all_coords: Vec<Point> = Vec::new();

    let right1 = Point::new(1, 0);
    let down1 = Point::new(0, 1);
    let left1 = Point::new(-1, 0);
    let up1 = Point::new(0, -1);

    let grid_edge = GridPoint::new('#', Point::new(0, 0));

    for (y, line) in input.lines().enumerate() {
        for (x, c) in line.chars().enumerate() {
            let loc = Point::new(
                TryInto::<i32>::try_into(x).unwrap() + 1i32,
                TryInto::<i32>::try_into(y).unwrap() + 1i32,
            );
            grid.insert(loc, GridPoint::new(c, loc));
            all_coords.push(loc);
        }
    }

    let mut prev_cost: i64 = grid.values().map(|g| g.cost).sum();
    loop {
        println!("{}", prev_cost);
        for loc in all_coords.clone() {
            let cur_trace = grid.get(&(loc)).unwrap_or(&grid_edge);
            let up_trace = grid.get(&(loc + up1)).unwrap_or(&grid_edge);
            let down_trace = grid.get(&(loc + down1)).unwrap_or(&grid_edge);
            let left_trace = grid.get(&(loc + left1)).unwrap_or(&grid_edge);
            let right_trace = grid.get(&(loc + right1)).unwrap_or(&grid_edge);

            let up_blockers = ['#', '-', 'L', 'J'];
            let down_blockers = ['#', '-', '7', 'F'];
            let left_blockers = ['#', 'J', '|', '7'];
            let right_blockers = ['#', '|', 'L', 'F'];

            if cur_trace.trace == '.' {
                // blockers
                if up_blockers.contains(&up_trace.trace)
                    && left_blockers.contains(&left_trace.trace)
                    && !down_blockers.contains(&down_trace.trace)
                    && !right_blockers.contains(&right_trace.trace)
                {
                    grid.entry(loc).and_modify(|g| g.update('F'));
                } else if up_blockers.contains(&up_trace.trace)
                    && right_blockers.contains(&right_trace.trace)
                    && !down_blockers.contains(&down_trace.trace)
                    && !left_blockers.contains(&left_trace.trace)
                {
                    grid.entry(loc).and_modify(|g| g.update('7'));
                } else if down_blockers.contains(&down_trace.trace)
                    && left_blockers.contains(&left_trace.trace)
                    && !up_blockers.contains(&up_trace.trace)
                    && !right_blockers.contains(&right_trace.trace)
                {
                    grid.entry(loc).and_modify(|g| g.update('L'));
                } else if down_blockers.contains(&down_trace.trace)
                    && right_blockers.contains(&right_trace.trace)
                    && !up_blockers.contains(&up_trace.trace)
                    && !left_blockers.contains(&left_trace.trace)
                {
                    grid.entry(loc).and_modify(|g| g.update('J'));
                } else if up_blockers.contains(&up_trace.trace)
                    && down_blockers.contains(&down_trace.trace)
                    && !left_blockers.contains(&left_trace.trace)
                    && !right_blockers.contains(&right_trace.trace)
                {
                    grid.entry(loc).and_modify(|g| g.update('-'));
                } else if left_blockers.contains(&left_trace.trace)
                    && right_blockers.contains(&right_trace.trace)
                    && !down_blockers.contains(&down_trace.trace)
                    && !up_blockers.contains(&up_trace.trace)
                {
                    grid.entry(loc).and_modify(|g| g.update('|'));
                }
                // connections
                else if ['|', 'F', '7'].contains(&up_trace.trace)
                    && ['L', 'F', '-'].contains(&left_trace.trace)
                {
                    grid.entry(loc).and_modify(|g| g.update('J'));
                } else if ['|', 'F', '7'].contains(&up_trace.trace)
                    && ['7', 'J', '-'].contains(&right_trace.trace)
                {
                    grid.entry(loc).and_modify(|g| g.update('L'));
                } else if ['|', 'L', 'J'].contains(&down_trace.trace)
                    && ['L', 'F', '-'].contains(&left_trace.trace)
                {
                    grid.entry(loc).and_modify(|g| g.update('7'));
                } else if ['|', 'L', 'J'].contains(&down_trace.trace)
                    && ['7', 'J', '-'].contains(&right_trace.trace)
                {
                    grid.entry(loc).and_modify(|g| g.update('F'));
                } else if ['|', 'F', '7'].contains(&up_trace.trace)
                    && ['|', 'L', 'J'].contains(&down_trace.trace)
                {
                    grid.entry(loc).and_modify(|g| g.update('|'));
                } else if ['L', 'F', '-'].contains(&left_trace.trace)
                    && ['7', 'J', '-'].contains(&right_trace.trace)
                {
                    grid.entry(loc).and_modify(|g| g.update('-'));
                }
            }
        }
        let cur_cost: i64 = grid.values().map(|g| g.cost).sum();
        if cur_cost == prev_cost {
            break;
        }
        prev_cost = cur_cost;
    }

    all_coords.iter().for_each(|p| {
        if p.x == 1 {
            print!("\n{}", grid.get(&Point::new(p.x, p.y)).unwrap().trace);
        } else {
            print!("{}", grid.get(&Point::new(p.x, p.y)).unwrap().trace);
        }
    });

    let p1_ans: i64 = grid.values().map(|g| g.cost).sum();
    println!("\nPart 1 ans: {:?}", p1_ans);

    let total_time = start.elapsed();
    println!("\nTotal time: {:?}", total_time);
}
