use anyhow::Result;
use std::cmp::Reverse;
use std::{
    collections::HashMap,
    fs::File,
    io::{BufRead, BufReader},
};

fn solve<K: Ord, F: Fn(i32) -> K>(comparator: F) -> Result<i32> {
    let mut map: HashMap<i32, i32> = HashMap::new();
    for line in BufReader::new(File::open("../input/day1.txt")?).lines() {
        let line: i32 = line?.parse()?;
        *map.entry(line).or_insert(0) += 1;
    }
    let mut items: Vec<(i32, i32)> = map.into_iter().collect();
    items.sort_by_key(|it| comparator(it.1));

    Ok(items.iter().take(3).map(|(id, _)| id).product::<i32>())
}

fn main() -> Result<()> {
    println!("Result 1: {}", solve(|c| Reverse(c))?);
    println!("Result 2: {}", solve(|c| c)?);
    Ok(())
}
