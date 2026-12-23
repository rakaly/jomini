use arena_serde::ArenaDeserialize;

#[derive(ArenaDeserialize)]
struct Unknown {
    #[arena(skip)]
    a: u8,
}

#[derive(ArenaDeserialize)]
struct Bare {
    #[arena]
    a: u8,
}

#[derive(ArenaDeserialize)]
struct UnexpectedValue {
    #[arena(duplicated = "yes")]
    a: u8,
}

#[derive(ArenaDeserialize)]
struct InvalidPath {
    #[arena(deserialize_with = "not a path")]
    a: u8,
}

#[derive(ArenaDeserialize)]
#[arena(rename_all = "Snake")]
enum UnknownRule {
    A,
}

fn main() {}
