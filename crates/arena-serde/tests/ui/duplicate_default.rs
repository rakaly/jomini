use arena_serde::ArenaDeserialize;

#[derive(ArenaDeserialize)]
struct Unit {
    #[arena(default = "full_strength", default)]
    strength: f64,
}

fn full_strength() -> f64 {
    1.0
}

fn main() {}
