use std::collections::HashSet;
use std::fs::File;
use std::io;
use std::io::{BufRead, BufReader};


use clap::Parser;

#[derive(Parser, Debug)]
#[command(version, about, long_about = None)]
struct Args {
    #[arg(short, long)]
    input: String
}

fn part1(grid: &HashSet<(isize, isize)>, grid_list: &[(isize, isize)]) -> usize {
    let mut d = 0;
    for (i, (r1, c1)) in grid_list.iter().enumerate() {
        for (r2, c2) in grid_list.iter().skip(i + 1) {
            if r1 == r2 && c1 < c2 {
                let dc = c2 - c1;

                let a = (r1 + dc, *c1);
                let b = (r2 + dc, *c2);
                if grid.contains(&a) && grid.contains(&b) {
                    d += 1;
                }
            }
        }
    }
    d
}

fn part2(grid: &HashSet<(isize, isize)>, grid_list: &[(isize, isize)]) -> usize {
    let mut d = 0;
    for (i, (r1, c1)) in grid_list.iter().enumerate() {
        for (r2, c2) in grid_list.iter().skip(i) {
            if !(c1 < c2) { continue; }
            let dr = r2 - r1;
            let dc = c2 - c1;
            if dc == 0 && dr == 0 { continue; }
            let a = (r1 - dc, c1 + dr);
            let b = (r2 - dc, c2 + dr);
            if grid.contains(&a) && grid.contains(&b) {
                d += 1;
            }
        }
    }
    d
}

fn main() -> io::Result<()> {
    let args = Args::parse();
    let file = File::open(args.input + "/2026/03.txt")?;
    let reader = BufReader::new(file);

    let mut grid: HashSet<_> = Default::default();
    let mut grid_list: Vec<_> = Default::default();
    for (row, line) in reader.lines().enumerate() {
        for (col, c) in line?.chars().enumerate() {
            if c == '#' {
                grid.insert((row as isize, col as isize));
                grid_list.push((row as isize, col as isize));
            }
        }
    }
    println!("2026.03:");
    let p1 = part1(&grid, &grid_list);
    let p2 = part2(&grid, &grid_list);
    println!("\tPart 1: {}", p1);
    println!("\tPart 2: {}", p2);
    Ok(())
}