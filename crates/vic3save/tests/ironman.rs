use arena_serde::{Arena, ArenaDeserialize};
use highway::HighwayHash;
use jomini::binary::TokenResolver;
use std::{
    collections::{BTreeMap, BTreeSet},
    error::Error,
    io::{BufWriter, Read},
    sync::LazyLock,
};
use vic3save::{
    BasicTokenResolver, DeserializeVic3, JominiFileKind, MeltOptions, SaveContentKind,
    Vic3BinaryDeserialization, Vic3Date, Vic3File, Vic3Melt,
    markets::{Vic3Good, mean_prices},
    models::Gamestate,
    savefile::Vic3Save,
};

mod utils;

static TOKENS: LazyLock<BasicTokenResolver> = LazyLock::new(|| {
    let file_data = pdx_fixtures::tokens("vic3");
    BasicTokenResolver::from_text_lines(file_data.as_slice()).unwrap()
});

#[test]
fn test_parse_ironman() -> Result<(), Box<dyn Error>> {
    if TOKENS.is_empty() {
        return Ok(());
    }

    let file = utils::request_file("egalitarian2.v3");
    let file = Vic3File::from_file(file)?;
    let save: Vic3Save = (&file).deserialize(&*TOKENS)?;

    assert_eq!(save.meta_data.version, String::from("1.7.1"));

    // Without a record, the world must not look destitute
    let arena = Arena::new();
    let SaveContentKind::Binary(mut content) = file.gamestate()? else {
        panic!("expected a binary save");
    };
    let save = Gamestate::deserialize_in_arena(&mut content.deserializer(&*TOKENS), &arena)?;
    let states = save.states.values().map(|x| &x.pop_statistics);
    let inhabited = states.filter(|x| x.people() > 0);
    let sol: Vec<_> = inhabited.map(|x| x.standard_of_living()).collect();
    assert_eq!(sol, [None; 966]);

    // This version wrote the amount of a good as a bare number
    let made = save.buildings.values().flat_map(|x| x.output_goods.iter());
    assert!(made.map(|(_, amount)| amount).sum::<f64>() > 100_000.0);
    Ok(())
}

#[test]
fn test_parse_observer() -> Result<(), Box<dyn Error>> {
    if TOKENS.is_empty() {
        return Ok(());
    }

    let file = utils::request_file("observer-1.15.3.v3");
    let file = Vic3File::from_file(file)?;
    let save: Vic3Save = (&file).deserialize(&*TOKENS)?;

    assert_eq!(save.meta_data.version, "1.15.3");
    assert_eq!(save.previous_played, []);
    // The country with the most income stands in for the player
    assert_eq!(save.get_last_played_country().definition, "CHI");

    let arena = Arena::new();
    let SaveContentKind::Binary(mut content) = file.gamestate()? else {
        panic!("expected a binary save");
    };
    let save = Gamestate::deserialize_in_arena(&mut content.deserializer(&*TOKENS), &arena)?;
    let (id, _) = save.wars.iter().nth(1).unwrap();
    let mut plays = save.diplomatic_plays.values();
    let play = plays.find(|x| x.war == Some(id)).unwrap();
    assert_eq!(play.kind, "dp_annex_war");
    let casualties: Vec<_> = play
        .casualties
        .iter()
        .map(|x| (x.country, x.total()))
        .collect();
    assert_eq!(casualties, [(play.initiator, 3675), (play.target, 2201)]);

    let countries = &save.country_manager;
    let mut countries = countries.database.iter();
    let (britain, _) = countries.find(|x| x.1.definition == "GBR").unwrap();
    let units = save.combat_units.values();
    assert_eq!(units.filter(|x| x.country == Some(britain)).count(), 156);

    let grain = Vic3Good::new(7);
    let world: BTreeMap<_, _> = save.markets.world_market.prices().collect();
    assert_eq!(world[&grain], 18.3333);
    let paid = mean_prices(save.buildings.values().flat_map(|x| x.trades()));
    assert!((paid[&grain] - 16.1816).abs() < 0.0001);
    Ok(())
}

#[test]
fn test_melt_snapshot() -> Result<(), Box<dyn Error>> {
    if TOKENS.is_empty() {
        return Ok(());
    }

    let file = utils::request_file("egalitarian2.v3");
    let file = Vic3File::from_file(file)?;
    let hasher = highway::HighwayHasher::default();
    let mut writer = BufWriter::with_capacity(0x8000, hasher);
    let options = MeltOptions::new().verbatim(true);
    (&file).melt(options, &*TOKENS, &mut writer)?;
    let hash = writer.into_inner().unwrap().finalize256();
    let hex = format!(
        "0x{:016x}{:016x}{:016x}{:016x}",
        hash[0], hash[1], hash[2], hash[3]
    );
    assert_eq!(
        hex,
        "0x4bdb41726678f8ff96dd6fa8610dcec1ac1a2d31b30f19e4e80f34c0eb24365d"
    );
    Ok(())
}

#[test]
fn test_melt_skips_ironman() -> Result<(), Box<dyn Error>> {
    if TOKENS.is_empty() {
        return Ok(());
    }

    let mut file = utils::request_file("america.v3");
    let mut content = Vec::new();
    file.read_to_end(&mut content)?;
    let file = Vic3File::from_slice(&content)?;

    let mut verbatim = Vec::new();
    (&file).melt(MeltOptions::new().verbatim(true), &*TOKENS, &mut verbatim)?;
    let mut melted = Vec::new();
    (&file).melt(MeltOptions::new(), &*TOKENS, &mut melted)?;

    let meta_field = "\tironman=no\n";
    let block = "ironman={\n\tironman=no\n\tdate=1.1.1\n\tsave_game=\"\"\n\tsave_interval=three_months\n\tstorage=local\n}\n";

    let verbatim_header = Vic3File::from_slice(&verbatim)?.header().clone();
    let melted_header = Vic3File::from_slice(&melted)?.header().clone();
    assert_eq!(
        melted_header.metadata_len(),
        verbatim_header.metadata_len() - meta_field.len() as u64
    );

    let verbatim = std::str::from_utf8(&verbatim[verbatim_header.header_len()..])?;
    assert_eq!(verbatim.matches(block).count(), 1);
    let expected = verbatim.replacen(block, "", 1);
    assert_eq!(expected.matches(meta_field).count(), 1);
    let expected = expected.replacen(meta_field, "", 1);

    let melted = std::str::from_utf8(&melted[melted_header.header_len()..])?;
    assert!(
        melted == expected,
        "melt should only drop the ironman fields"
    );
    Ok(())
}

#[test]
fn test_parse_ironman_slice() -> Result<(), Box<dyn Error>> {
    if TOKENS.is_empty() {
        return Ok(());
    }

    let mut file = utils::request_file("america.v3");
    let mut content = Vec::new();
    file.read_to_end(&mut content)?;
    let file = Vic3File::from_slice(&content)?;
    assert_eq!(file.header().kind(), vic3save::SaveHeaderKind::SplitBinary);
    let save: Vic3Save = (&file).deserialize(&*TOKENS)?;

    assert_eq!(save.meta_data.version, String::from("1.9.2"));
    // Its seven equal values of the first day are one count.
    let people = &save
        .get_last_played_country()
        .pop_statistics
        .trend_population;
    let start = Vic3Date::from_ymdh(1836, 1, 1, 0);
    assert!(people.iter().eq([(start, 15_681_769.0)]));
    Ok(())
}

#[test]
fn test_gamestate_is_the_same_from_binary_and_text() -> Result<(), Box<dyn Error>> {
    if TOKENS.is_empty() {
        return Ok(());
    }

    let file = Vic3File::from_file(utils::request_file("america.v3"))?;
    let arena = Arena::new();
    let SaveContentKind::Binary(mut content) = file.gamestate()? else {
        panic!("expected a binary save");
    };
    let save = Gamestate::deserialize_in_arena(&mut content.deserializer(&*TOKENS), &arena)?;

    let mut melted = Vec::new();
    (&file).melt(MeltOptions::new(), &*TOKENS, &mut melted)?;
    let melted = Vic3File::from_slice(&melted)?;
    let SaveContentKind::Text(mut content) = melted.gamestate()? else {
        panic!("expected a text save");
    };
    let text = Gamestate::deserialize_in_arena(&mut content.deserializer(), &arena)?;
    assert!(save == text);

    let countries = save.country_manager.database.iter();
    let living: BTreeSet<_> = countries.filter(|x| !x.1.dead).map(|x| x.0).collect();
    let ranked = save.country_rankings.iter().map(|x| x.country).collect();
    assert_eq!(living, ranked);

    let (_, player) = save.players.iter().next().unwrap();
    let country = save.country_manager.database.get(player.country).unwrap();
    assert_eq!(country.definition, "USA");
    let [previous] = save.previous_played else {
        panic!("expected one player");
    };
    assert_eq!(
        (previous.name, previous.country),
        (player.user, player.country)
    );
    // The census of 1840 counted 17.1 million
    let people = country.pop_statistics.people();
    assert!((12_000_000..18_000_000).contains(&people), "{people}");
    let sol = country.pop_statistics.standard_of_living().unwrap();
    assert!((8.0..15.0).contains(&sol), "{sol}");

    // Most of a family depends on one worker
    let owner = |id| save.states.get(id).and_then(|x| x.country);
    let workers: i64 = save
        .pops
        .values()
        .filter(|x| owner(x.location) == Some(player.country))
        .filter(|x| {
            x.workplace
                .is_some_and(|id| save.buildings.get(id).is_some())
        })
        .map(|x| x.workforce.0)
        .sum();
    assert!((people / 5..people / 3).contains(&workers), "{workers}");

    // Every land province in the game's map files is in exactly one state
    let mut provinces: Vec<_> = save
        .states
        .iter()
        .flat_map(|x| x.1.provinces.iter())
        .collect();
    assert_eq!(provinces.len(), 40_718);
    provinces.sort_unstable();
    provinces.dedup();
    assert_eq!(provinces.len(), 40_718);
    Ok(())
}

#[test]
fn test_melt_1_9_snapshot() -> Result<(), Box<dyn Error>> {
    if TOKENS.is_empty() {
        return Ok(());
    }

    let mut file = utils::request_file("america.v3");
    let mut content = Vec::new();
    file.read_to_end(&mut content)?;
    let file = Vic3File::from_slice(&content)?;
    let hasher = highway::HighwayHasher::default();
    let mut writer = BufWriter::with_capacity(0x8000, hasher);
    (&file).melt(MeltOptions::new(), &*TOKENS, &mut writer)?;
    let hash = writer.into_inner().unwrap().finalize256();
    let hex = format!(
        "0x{:016x}{:016x}{:016x}{:016x}",
        hash[0], hash[1], hash[2], hash[3]
    );
    assert_eq!(
        hex,
        "0x98ef51cfabdd7a941dcf4cf56c778c5e909126e3e6c159a1fe09428096f94c8a"
    );
    Ok(())
}

#[test]
fn test_melt_1_9_meta_snapshot() -> Result<(), Box<dyn Error>> {
    if TOKENS.is_empty() {
        return Ok(());
    }

    let mut file = utils::request_file("america.v3");
    let mut content = Vec::new();
    file.read_to_end(&mut content)?;
    let file = Vic3File::from_slice(&content)?;
    let JominiFileKind::Zip(vic3_zip) = file.kind() else {
        panic!("Expected a zip file kind");
    };
    let mut meta = vic3_zip.meta().unwrap();
    let hasher = highway::HighwayHasher::default();
    let mut writer = BufWriter::with_capacity(0x8000, hasher);
    meta.melt(MeltOptions::new(), &*TOKENS, &mut writer)?;
    let hash = writer.into_inner().unwrap().finalize256();
    let hex = format!(
        "0x{:016x}{:016x}{:016x}{:016x}",
        hash[0], hash[1], hash[2], hash[3]
    );
    assert_eq!(
        hex,
        "0x46240061b28842c9c03be0e79fecd98e18b2d750c9385180aa0345d12fa1a132"
    );
    Ok(())
}

#[test]
fn test_melt_inlined_meta_snapshot() -> Result<(), Box<dyn Error>> {
    if TOKENS.is_empty() {
        return Ok(());
    }

    // The header from a real save file. But was 70MB compressed, so I stripped
    // it to just the header (with a dummy zip file appended to it).
    let data = include_bytes!("fixtures/inlined_meta.v3");

    let file = Vic3File::from_slice(&data[..])?;
    let JominiFileKind::Zip(vic3_zip) = file.kind() else {
        panic!("Expected a zip file kind");
    };
    let mut meta = vic3_zip.meta().unwrap();

    let hasher = highway::HighwayHasher::default();
    let mut writer = BufWriter::with_capacity(0x8000, hasher);
    meta.melt(MeltOptions::new(), &*TOKENS, &mut writer)?;
    let hash = writer.into_inner().unwrap().finalize256();
    let hex = format!(
        "0x{:016x}{:016x}{:016x}{:016x}",
        hash[0], hash[1], hash[2], hash[3]
    );
    assert_eq!(
        hex,
        "0xbdbc6a21a49fba27e9f4c0f1e61a3b429be377ac859c91a415f51d17b0e1b211"
    );
    Ok(())
}
