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

fn part1(instructions: &str) -> usize {
    let mut pos = 'r';
    let mut d = 0;
    for c in instructions.chars() {
        d += distance(pos, c);
        pos = c;
    }
    d
}

fn part2(instructions: &str) -> usize {
    let mut d = 0;
    let mut pos = 'r';
    for c in "rvbgyo".chars() {
        let count = instructions.chars().filter(|&a| a == c).count();
        if count > 0 {
            d += distance(pos, c) + 6 * (count - 1);
            pos = c;
        }
    }
    d
}

fn distance(pos: char, c: char) -> usize {
    match (pos, c) {
        ('r', 'o') => 1,
        ('r', 'y') => 2,
        ('r', 'g') => 3,
        ('r', 'b') => 4,
        ('r', 'v') => 5,
        ('o', 'y') => 1,
        ('o', 'g') => 2,
        ('o', 'b') => 3,
        ('o', 'v') => 4,
        ('o', 'r') => 5,
        ('y', 'g') => 1,
        ('y', 'b') => 2,
        ('y', 'v') => 3,
        ('y', 'r') => 4,
        ('y', 'o') => 5,
        ('g', 'b') => 1,
        ('g', 'v') => 2,
        ('g', 'r') => 3,
        ('g', 'o') => 4,
        ('g', 'y') => 5,
        ('b', 'v') => 1,
        ('b', 'r') => 2,
        ('b', 'o') => 3,
        ('b', 'y') => 4,
        ('b', 'g') => 5,
        ('v', 'r') => 1,
        ('v', 'o') => 2,
        ('v', 'y') => 3,
        ('v', 'g') => 4,
        ('v', 'b') => 5,
        (_, _) => 6
    }
}

fn main() -> io::Result<()> {
    let args = Args::parse();
    let file = File::open(args.input + "/2026/02.txt")?;
    let mut reader = BufReader::new(file);
    let mut instructions = Default::default();
    let _ = reader.read_line(&mut instructions);
    instructions.pop();
    println!("2026.02:");

    let p1 = part1(&instructions);
    let p2 = part2(&instructions);
    println!("\tPart 1: {}", p1);
    println!("\tPart 2: {}", p2);
    Ok(())
}