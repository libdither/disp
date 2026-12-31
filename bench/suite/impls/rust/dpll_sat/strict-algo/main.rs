fn search(clauses: &[(u32, u32)], mut assigned: u32, mut truth: u32) -> Option<u32> {
    loop {
        let before = assigned;
        for &(vars, positive) in clauses {
            if !(truth ^ positive) & assigned & vars != 0 {
                continue;
            }
            let free = vars & !assigned;
            if free == 0 {
                return None;
            }
            if free.is_power_of_two() {
                assigned |= free;
                truth |= free & positive;
            }
        }
        if before == assigned {
            break;
        }
    }
    if assigned == (1 << 30) - 1 {
        return Some(truth);
    }
    let bit = (assigned + 1) & !assigned;
    search(clauses, assigned | bit, truth).or_else(|| search(clauses, assigned | bit, truth | bit))
}

fn main() {
    let n: usize = std::env::args()
        .nth(1)
        .map(|s| s.parse().unwrap())
        .unwrap_or(20);
    let mut state = 0x123456789abcdef0u64;
    let mut h = 0xcbf29ce484222325u64;
    let mut sat = 0;
    for _ in 0..n {
        let mut clauses = [(0u32, 0u32); 130];
        for (vars, positive) in &mut clauses {
            while vars.count_ones() < 3 {
                state = state
                    .wrapping_mul(6364136223846793005)
                    .wrapping_add(1442695040888963407);
                let bit = 1 << ((state >> 33) % 30);
                if *vars & bit != 0 {
                    continue;
                }
                *vars |= bit;
                if (state >> 32) & 1 != 0 {
                    *positive |= bit;
                }
            }
        }
        if let Some(model) = search(&clauses, 0, 0) {
            sat += 1;
            for i in 0..30 {
                h = (h ^ ((model >> i) & 1) as u64).wrapping_mul(1099511628211);
            }
        }
    }
    println!("{} {} {:016x}", sat, n - sat, h);
}
