use anyhow::Result;
use std::cmp::Reverse;
use std::{
    collections::HashMap,
    fs::File,
    io::{BufRead, BufReader},
};

fn main() -> Result<()> {
    let mut map: HashMap<i32, i32> = HashMap::new();
    for line in BufReader::new(File::open("../input/day1-test.txt")?).lines() {
        // Make line an int:
        let line: i32 = line?.parse()?;
        let old = map.get(&line).unwrap_or(&0);
        map.insert(line, old + 1);
    }
    let mut items: Vec<(&i32, &i32)> = map.iter().collect();
    items.sort_by_key(|it| Reverse(it.1));

    println!("{:?}", items.iter().take(3).map(|it| it.0).product::<i32>());
    Ok(())
}
