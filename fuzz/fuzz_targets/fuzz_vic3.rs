#![no_main]
use arena_serde::{Arena, ArenaDeserialize};
use libfuzzer_sys::fuzz_target;
use std::sync::LazyLock;
use vic3save::{
    BasicTokenResolver, DeserializeVic3, SaveContentKind, Vic3BinaryDeserialization, Vic3Melt,
    models::Gamestate, savefile::Vic3Save,
};

static TOKENS: LazyLock<BasicTokenResolver> = LazyLock::new(|| {
    let file_data = pdx_fixtures::tokens("vic3");
    BasicTokenResolver::from_text_lines(file_data.as_slice()).unwrap()
});

fn run(data: &[u8]) -> Result<(), Box<dyn std::error::Error>> {
    let file = vic3save::Vic3File::from_slice(data)?;

    // Melt the file
    let mut sink = std::io::sink();
    let _ = (&file).melt(vic3save::MeltOptions::new(), &*TOKENS, &mut sink);

    // Try to deserialize the save
    let _: Result<Vic3Save, _> = (&file).deserialize(&*TOKENS);
    let arena = Arena::new();
    match file.gamestate()? {
        SaveContentKind::Text(mut txt) => {
            let _ = Gamestate::deserialize_in_arena(&mut txt.deserializer(), &arena);
        }
        SaveContentKind::Binary(mut bin) => {
            let _ = Gamestate::deserialize_in_arena(&mut bin.deserializer(&*TOKENS), &arena);
        }
    }

    Ok(())
}

fuzz_target!(|data: &[u8]| {
    let _ = run(data);
});
