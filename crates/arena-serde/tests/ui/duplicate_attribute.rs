use arena_serde::ArenaDeserialize;

#[derive(ArenaDeserialize)]
struct Field {
    #[arena(rename = "b", rename = "c")]
    a: u8,
}

#[derive(ArenaDeserialize)]
struct With {
    #[arena(deserialize_with = "first")]
    #[arena(deserialize_with = "second")]
    a: u8,
}

#[derive(ArenaDeserialize)]
#[arena(rename_all = "lowercase", rename_all = "UPPERCASE")]
enum RenameAll {
    A,
}

#[derive(ArenaDeserialize)]
enum Variant {
    #[arena(rename = "b", rename = "c")]
    A,
}

fn main() {}
