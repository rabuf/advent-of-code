use std::collections::HashMap;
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

fn main() -> io::Result<()> {
    let args = Args::parse();
    let file = File::open(args.input + "/2026/01.txt")?;
    let reader = BufReader::new(file);
    let mut counts = HashMap::new();
    for line in reader.lines() {
        let line = line?;
        let n = line.parse::<u64>().unwrap();
        *counts.entry(n).or_insert(0) += 1;
    }
    println!("2026.01:");
    let mut sorted: Vec<_> = counts.into_iter().collect();
    sorted.sort_by(|a, b| b.1.cmp(&a.1));
    let p1: u64 = sorted.iter().take(3).map(|a| a.0).product();
    let p2: u64 = sorted.iter().rev().take(3).map(|a| a.0).product();
    println!("\tPart 1: {}", p1);
    println!("\tPart 2: {}", p2);
    Ok(())
}