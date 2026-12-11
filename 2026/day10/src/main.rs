use std::cmp::Ordering;
use std::collections::BinaryHeap;
use std::fs;
use std::ops::{Add, Sub};
use std::time::Instant;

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
    coords: Point,
    heuristic: i32,
    cost_to_point: i32,
    cost: i32,
    came_from: Point,
}

fn heuristic_cost(cur_coords: Point, goal_coords: Point) -> i32 {
    (cur_coords.x - goal_coords.x).abs() + (cur_coords.y - goal_coords.y).abs()
}

impl GridPoint {
    fn new(coords: Point, goal: Point, cost_to_point: i32, came_from: Point) -> Self {
        let heuristic = heuristic_cost(coords, goal);
        let cost = cost_to_point + heuristic;
        GridPoint {
            coords,
            heuristic,
            cost_to_point,
            cost,
            came_from,
        }
    }
}

// The priority queue depends on `Ord`.
impl Ord for GridPoint {
    fn cmp(&self, other: &Self) -> Ordering {
        other
            .cost
            .cmp(&self.cost)
            // in case of tie then break this with x and y coords
            .then_with(|| self.coords.x.cmp(&other.coords.x))
            .then_with(|| self.coords.y.cmp(&other.coords.y))
    }
}

// `PartialOrd` needs to be implemented as well.
impl PartialOrd for GridPoint {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

fn a_star(grid_points: Vec<Point>, start: Point, goal: Point) -> i32 {
    let directions = vec![
        Point::new(1, 0),
        Point::new(0, 1),
        Point::new(-1, 0),
        Point::new(0, -1),
    ];

    let mut queue: BinaryHeap<GridPoint> = BinaryHeap::new();

    let mut visited: Vec<Point> = Vec::new();

    queue.push(GridPoint::new(start, goal, 0, start));
    visited.push(start);

    while let Some(cur_gridpoint) = queue.pop() {
        if cur_gridpoint.coords == goal {
            return cur_gridpoint.cost;
        }

        for direction in directions.clone() {
            let neighbour = cur_gridpoint.coords + direction;
            if grid_points.contains(&neighbour) && !visited.contains(&neighbour) {
                queue.push(GridPoint::new(
                    neighbour,
                    goal,
                    cur_gridpoint.cost_to_point + 1,
                    cur_gridpoint.coords,
                ));
                visited.push(neighbour);
            }
        }
    }

    unreachable!()
}

fn main() {
    let start = Instant::now();
    let input = fs::read_to_string("inputs/day10.txt").unwrap();

    let mut all_coords: Vec<Point> = Vec::new();
    let mut robots_starts: Vec<Point> = Vec::new();
    let mut robots_finish: Vec<Point> = Vec::new();
    let mut region_breaks: Vec<usize> = Vec::new();

    for (y, line) in input.lines().enumerate() {
        if line == "" {
            region_breaks.push(robots_starts.len());
        }
        for (x, c) in line.chars().enumerate() {
            if ['.', '@', 'S'].contains(&c) {
                let loc = Point::new(
                    TryInto::<i32>::try_into(x).unwrap() + 1i32,
                    TryInto::<i32>::try_into(y).unwrap() + 1i32,
                );
                all_coords.push(loc);
                if c == '@' {
                    robots_starts.push(loc);
                }
                if c == 'S' {
                    robots_finish.push(loc);
                }
            }
        }
    }

    let mut region_costs: Vec<Vec<i32>> = vec![Vec::new(); region_breaks.len() + 1];
    //region_breaks.insert(0,0);
    for (n, (start, goal)) in robots_starts.iter().zip(robots_finish.iter()).enumerate() {
        let region_index = region_breaks
            .clone()
            .iter()
            .position(|&x| x > n)
            .unwrap_or(region_breaks.len());
        region_costs[region_index].push(a_star(all_coords.clone(), *start, *goal));
    }

    let p1_ans: i64 = region_costs
        .into_iter()
        .map(|x| x.into_iter().map(|y| y as i64).sum::<i64>())
        .product();

    println!("\nPart 1 ans: {:?}", p1_ans);

    let total_time = start.elapsed();
    println!("\nTotal time: {:?}", total_time);
}
