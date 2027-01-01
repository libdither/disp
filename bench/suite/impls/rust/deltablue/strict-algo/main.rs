// Reverse the determining path from the edit to the displaced stay.
fn redirect(owner: &mut [usize], mut root: usize) -> Vec<usize> {
    let mut plan = Vec::new();
    let mut prev = root;
    while owner[root] != root {
        let parent = owner[root];
        owner[root] = prev;
        plan.push(parent);
        prev = root;
        root = parent;
    }
    owner[root] = prev;
    plan
}

fn main() {
    let n: usize = std::env::args().nth(1).map_or(50, |s| s.parse().unwrap());
    let (scale, offset) = (3 * n + 1, 3 * n + 2);
    let mut value = vec![0i64; offset + 1];
    let mut owner: Vec<_> = (0..=offset).collect();
    value[scale] = 10;
    value[offset] = 1000;
    for i in 0..n {
        owner[i] = i + 1;
        let src = n + i + 1;
        value[src] = (i + 1) as i64;
        owner[src + n] = src;
        value[src + n] = value[src] * 10 + 1000;
    }

    let mut checksum = 0i64;
    let edits = [(0, 0), (2 * n, 17), (3 * n, 1050), (scale, 5), (offset, 2000)];
    for (edit, target) in edits {
        let mut plan = redirect(&mut owner, edit);
        let stay = *plan.last().unwrap_or(&edit);
        if edit >= scale {
            plan.extend(2 * n + 1..=3 * n);
        } else if edit > n && edit <= 2 * n {
            plan.push(edit + n);
        }
        let steps = if edit == 0 { 100 } else { 10 };
        for step in 0..steps {
            value[edit] = if edit == 0 { step } else { target };
            for &dst in &plan {
                let x = value[owner[dst]];
                value[dst] = if dst > 2 * n {
                    x * value[scale] + value[offset]
                } else if dst > n {
                    (x - value[offset]) / value[scale]
                } else {
                    x
                };
                checksum += value[dst];
            }
        }
        redirect(&mut owner, stay);
    }
    println!("{} {} {} {}", checksum, value[n], value[2 * n], value[3 * n]);
}
