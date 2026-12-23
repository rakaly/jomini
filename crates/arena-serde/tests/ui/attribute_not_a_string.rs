use arena_serde::ArenaDeserialize;

#[derive(ArenaDeserialize)]
struct Alias {
    #[arena(alias = 1)]
    a: u8,
}

#[derive(ArenaDeserialize)]
struct With {
    #[arena(deserialize_with = parse)]
    a: u8,
}

#[derive(ArenaDeserialize)]
struct Rename {
    #[arena(rename = b"b")]
    a: u8,
}

#[derive(ArenaDeserialize)]
#[arena(rename_all = 1)]
enum RenameAll {
    A,
}

#[derive(ArenaDeserialize)]
enum RenameVariant {
    #[arena(rename = 1)]
    A,
}

fn main() {}
