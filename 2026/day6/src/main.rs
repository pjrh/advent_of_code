use std::fs;
use std::time::Instant;
//use itertools::Itertools;
use std::collections::HashMap;
use std::collections::HashSet;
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

fn main() {
    let start = Instant::now();
    let input = fs::read_to_string("inputs/day6.txt").unwrap();

    let mut connections: HashMap<usize, HashSet<usize>> = HashMap::new();

    input.lines().for_each(|line| {
        let line_ids: Vec<_> = line.split("-").collect();

        let light1: usize = line_ids[0].parse().unwrap();
        let lights2: HashSet<usize> = line_ids[1].split(",").map(|n| n.parse().unwrap()).collect();

        connections
            .entry(light1)
            .and_modify(|values| {
                lights2.clone().into_iter().for_each(|light| {
                    values.insert(light);
                })
            })
            .or_insert(lights2.clone());

        lights2.clone().into_iter().for_each(|light| {
            connections
                .entry(light)
                .and_modify(|values| {
                    values.insert(light1);
                })
                .or_insert(HashSet::from([light1]));
        });
    });

    let mut layers: Vec<HashSet<usize>> = vec![HashSet::new()];
    let mut not_middle_lights: HashSet<usize> = HashSet::new();
    let mut current_layer: usize = 1;
    let mut layer_corners: HashSet<usize> = HashSet::new();

    while not_middle_lights.len() < connections.len() {
        let mut new_layer: HashSet<usize> = HashSet::new();
        for (light_id, connected_lights) in &connections {
            if !not_middle_lights.contains(light_id) {
                let num_connections = connected_lights
                    .difference(&layers[current_layer - 1])
                    .collect::<Vec<_>>()
                    .len();

                if [0, 2, 3].contains(&num_connections) {
                    new_layer.insert(*light_id);
                    not_middle_lights.insert(*light_id);
                }

                if [0, 2].contains(&num_connections) {
                    layer_corners.insert(*light_id);
                }
            }
        }
        layers.append(&mut vec![new_layer]);
        //println!("{:?}", layers[current_layer]);
        current_layer += 1;
    }

    println!("Part 1 ans: {:?}", layers.last().unwrap());
    let total_time = start.elapsed();

    let mut coords: HashMap<usize, Point> = HashMap::new();
    let mut next_coord = Point::new(1, 1);

    // find an outer corner
    let first_id = layer_corners
        .intersection(&layers[1])
        .copied()
        .min()
        .unwrap();

    let directions = vec![
        Point::new(1, 0),
        Point::new(0, 1),
        Point::new(-1, 0),
        Point::new(0, -1),
    ];

    let mut next_id = first_id;
    let mut cur_id = first_id;
    let mut prev_id = first_id;
    for layer_num in 1..layers.len() {
        //println!("Layer {}", layer_num);

        if layer_num > 1 {
            next_id = connections
                .get(&cur_id)
                .unwrap()
                .intersection(&layers[layer_num])
                .copied()
                //.filter(|id| *id != prev_id)
                .next()
                .unwrap();

            next_coord = next_coord - directions[3]; //offset because was going to go to first corner of layer again
            next_coord = next_coord + directions[0];
        }

        let mut corners_found = 0;
        for n in 1..=layers[layer_num].len() {
            if layer_corners.contains(&next_id) {
                //println!("Corner found on {} ({})", n, next_id);
                corners_found += 1;
            }

            //println!("{} {:?}", next_id, next_coord);

            coords.insert(next_id, next_coord);

            if layer_num < layers.len() - 1 {
                cur_id = next_id;

                let mut next_ids = connections
                    .get(&cur_id)
                    .unwrap()
                    .intersection(&layers[layer_num])
                    .copied()
                    .filter(|id| *id != prev_id);

                if layer_num > 1 && n == 1 {
                    next_id = next_ids.next().unwrap();

                    let id_above = connections
                        .get(&next_id)
                        .unwrap()
                        .intersection(&layers[layer_num - 1])
                        .copied()
                        //.filter(|id| *id != prev_id)
                        .next()
                        .unwrap();

                    let coords_above = *coords.get(&id_above).unwrap();

                    if coords_above.y != next_coord.y - 1 {
                        next_id = next_ids.next().unwrap();
                    }
                } else {
                    next_id = next_ids.next().unwrap();
                }

                prev_id = cur_id;
                next_coord = next_coord + directions[corners_found - 1];
            }
        }
    }

    println!("ID 1 in my coords: {:?}", coords.get(&1).unwrap());
    println!("ID 2 in my coords: {:?}", coords.get(&2).unwrap());
    println!("ID 3 in my coords: {:?}", coords.get(&3).unwrap());
    println!("ID 2026 in my coords: {:?}", coords.get(&2026).unwrap());

    // at this point I worked out the coordinate by hand...

    println!("Total time: {:?}", total_time);
}
