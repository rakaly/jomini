use arena_serde::{Arena, ArenaDeserialize};
use serde::Deserialize;
use std::error::Error;
use vic3save::{
    JominiFileKind, SaveContentKind, SaveDataKind, Vic3Date, Vic3File, models::Gamestate,
};

mod utils;

#[test]
fn can_parse_debug() -> Result<(), Box<dyn Error>> {
    #[derive(Debug, Deserialize, PartialEq)]
    struct MetaData {
        version: String,
        game_date: Vic3Date,
    }

    #[derive(Debug, Deserialize, PartialEq)]
    struct MyMetaHeader {
        meta_data: MetaData,
    }

    let file = utils::request_file("chile-debug.v3");
    let file = Vic3File::from_file(file)?;
    let JominiFileKind::Uncompressed(SaveDataKind::Text(text)) = file.kind() else {
        panic!("Expected text file");
    };

    let out: MyMetaHeader = text.deserializer().deserialize()?;

    let expected = MyMetaHeader {
        meta_data: MetaData {
            version: String::from("1.1.2"),
            game_date: Vic3Date::from_ymdh(1837, 9, 13, 0),
        },
    };

    assert_eq!(&out, &expected);

    // It names who plays and the two sides of a pact in the older form.
    let arena = Arena::new();
    let SaveContentKind::Text(mut content) = file.gamestate()? else {
        panic!("Expected a text save");
    };
    let save = Gamestate::deserialize_in_arena(&mut content.deserializer(), &arena)?;
    let tag = |id| save.country_manager.database.get(id).unwrap().definition;
    let [player] = save.previous_played else {
        panic!("Expected one player");
    };
    assert_eq!(
        (tag(player.country), save.players.values().count()),
        ("CHL", 0)
    );
    let mut subjects = save.pacts.values().filter(|x| x.action == "personal_union");
    let targets = subjects.next().unwrap().targets;
    assert_eq!((tag(targets.first), tag(targets.second)), ("NET", "LUX"));

    Ok(())
}
