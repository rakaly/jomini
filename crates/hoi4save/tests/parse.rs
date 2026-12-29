use highway::HighwayHash;
use hoi4save::{
    file::Hoi4FsFileKind,
    models::{Hoi4Save, ProvinceId, StateId, Variable, VariableValue},
    BasicTokenResolver, Encoding, Hoi4BinaryFormat, Hoi4Date, Hoi4File, MeltOptions, PdsDate,
};
use jomini::binary::{BinaryFormatDeserializer, TokenResolver};
use serde::Deserialize;
use std::{collections::HashMap, error::Error, sync::LazyLock};

mod utils;

static TOKENS: LazyLock<BasicTokenResolver> = LazyLock::new(|| {
    let file_data = pdx_fixtures::tokens("hoi4");
    BasicTokenResolver::from_text_lines(file_data.as_slice()).unwrap()
});

fn state(id: u32) -> StateId {
    StateId::new(id).unwrap()
}

fn province(id: u32) -> ProvinceId {
    ProvinceId::new(id).unwrap()
}

#[test]
fn test_hoi4_text_map_data() -> Result<(), Box<dyn Error>> {
    let file = utils::request_file("1.10-normal-text.hoi4");
    let mut file = Hoi4File::from_file(file)?;
    let save = file.parse_save(&*TOKENS)?;

    assert_eq!(file.encoding(), Encoding::Plaintext);
    assert_eq!(save.player, Some("FRA".parse()?));
    assert_eq!(save.date.game_fmt().to_string(), "1936.1.1.12");

    let corsica = &save.states[&state(1)];
    assert_eq!(corsica.owner.map(|x| x.to_string()).as_deref(), Some("FRA"));
    assert_eq!(corsica.buildings.civilian_factories.level, 1);
    assert!(save.states.len() > 500);
    assert!(save.version.is_some());

    let france = save.country("FRA".parse()?).unwrap();
    assert_eq!(france.capital, StateId::new(16));
    assert_eq!(france.cosmetic_tag, None);
    let ruling_party = france
        .politics
        .as_ref()
        .and_then(|x| x.ruling_party.as_deref());
    assert_eq!(ruling_party, Some("democratic"));

    let canada = save.country("CAN".parse()?).unwrap();
    assert_eq!(canada.cosmetic_tag.as_deref(), Some("CAN_UK"));
    Ok(())
}

#[test]
fn test_empty_tags_are_none() -> Result<(), Box<dyn Error>> {
    let data = br#"HOI4txt
player="FRA"
date="1936.1.1.12"
countries={
    FRA={
        cosmetic_tag=""
    }
}
states={
    1={
        owner=""
        controller="---"
    }
}
provinces={
    2={
        controller=""
    }
}
"#;
    let file = Hoi4File::from_slice(data)?;
    let save = file.parse_save(&*TOKENS)?;
    assert_eq!(save.countries[0].1.cosmetic_tag, None);
    assert!(save.states[&state(1)].owner.is_none());
    assert!(save.states[&state(1)].controller.is_none());
    assert!(save.provinces[&province(2)].controller.is_none());
    Ok(())
}

#[test]
fn test_hoi4_text_custom_deserialization_file() -> Result<(), Box<dyn Error>> {
    let file = utils::request_file("1.10-normal-text.hoi4");
    let hoi4file = Hoi4File::from_file(file)?;
    let Hoi4FsFileKind::Text(hoi4txt) = hoi4file.kind() else {
        panic!("expected text file kind");
    };

    #[derive(Deserialize, Debug, Clone)]
    pub struct CustomHoi4Save {
        pub date: Hoi4Date,
    }

    let save: CustomHoi4Save = hoi4txt.as_ref().deserializer().deserialize()?;
    assert_eq!(
        save.date.game_fmt().to_string(),
        String::from("1936.1.1.12")
    );
    Ok(())
}

#[test]
fn test_hoi4_normal_bin() -> Result<(), Box<dyn Error>> {
    if TOKENS.is_empty() {
        return Ok(());
    }

    let file = utils::request_file("1.10-normal.hoi4");
    let mut file = Hoi4File::from_file(file)?;
    let save = file.parse_save(&*TOKENS)?;
    assert_eq!(file.encoding(), Encoding::Binary);
    assert_eq!(save.player, Some("FRA".parse()?));
    assert_eq!(
        save.date.game_fmt().to_string(),
        String::from("1936.1.1.12")
    );
    Ok(())
}

#[test]
fn test_hoi4_ironman() -> Result<(), Box<dyn Error>> {
    if TOKENS.is_empty() {
        return Ok(());
    }

    let file = utils::request_file("1.10-ironman.hoi4");
    let mut file = Hoi4File::from_file(file)?;
    let save = file.parse_save(&*TOKENS)?;
    assert_eq!(file.encoding(), Encoding::Binary);
    assert_eq!(save.player, Some("FRA".parse()?));
    assert_eq!(
        save.date.game_fmt().to_string(),
        String::from("1936.1.1.12")
    );
    Ok(())
}

#[test]
fn test_hoi4_1_19_text_map_data() -> Result<(), Box<dyn Error>> {
    let file = utils::request_file("MAN_1938.hoi4");
    let mut file = Hoi4File::from_file(file)?;
    let save = file.parse_save(&*TOKENS)?;
    assert_eq!(file.encoding(), Encoding::Plaintext);
    assert_eq!(save.player, Some("MAN".parse()?));
    assert_eq!(save.date.game_fmt().to_string(), "1938.1.11.3");
    assert_eq!(
        save.version.as_deref(),
        Some("Operation Postern v1.19.3.0.c01a (5632)")
    );

    let manchukuo = save.country("MAN".parse()?).unwrap();
    assert_eq!(manchukuo.capital, StateId::new(328));
    let ruling_party = manchukuo
        .politics
        .as_ref()
        .and_then(|x| x.ruling_party.as_deref());
    assert_eq!(ruling_party, Some("fascism"));

    let canada = save.country("CAN".parse()?).unwrap();
    assert_eq!(canada.cosmetic_tag.as_deref(), Some("CAN_UK"));

    let state = &save.states[&state(608)];
    assert_eq!(state.owner.map(|x| x.to_string()).as_deref(), Some("CHI"));
    assert_eq!(
        state.controller.map(|x| x.to_string()).as_deref(),
        Some("JAP")
    );

    let province = &save.provinces[&province(1027)];
    assert_eq!(
        province.controller.map(|x| x.to_string()).as_deref(),
        Some("JAP")
    );

    let (tag, _) = save.players().next().unwrap();
    assert_eq!(tag.unwrap().as_str(), "MAN");
    let nationalist_spain = save.country("D01".parse()?).unwrap();
    assert_eq!(nationalist_spain.original_tag, Some("SPR".parse()?));

    let japan = save.country("JAP".parse()?).unwrap();
    let relations = &japan.diplomacy.relations;
    let war = relations.wars.iter().find(|x| x.second.is(b"CHI")).unwrap();
    assert_eq!(war.start_date.game_fmt().to_string(), "1937.7.2.9");
    assert_eq!(
        (war.first_casualties, war.second_casualties),
        (98255, 339037)
    );
    assert_eq!(war.first_score.captured_provinces.len(), 41);
    assert_eq!(war.second_score.captured_provinces.len(), 4);
    assert!(relations.subjects.iter().any(|x| x.subject.is(b"MAN")));
    assert_eq!(
        manchukuo
            .diplomacy
            .autonomy_state
            .as_ref()
            .unwrap()
            .current_state,
        "autonomy_wtt_imperial_protectorate"
    );
    assert!(japan.diplomacy.autonomy_state.is_none());

    let divisions = &japan.units.divisions;
    let men: u32 = divisions.iter().map(|x| x.army_manpower.value).sum();
    assert_eq!((divisions.len(), men), (82, 708701));
    assert_eq!(japan.units.ships().count(), 219);
    let wings = save.air_wings.iter().filter(|x| x.tag.is(b"JAP"));
    assert_eq!(wings.map(|x| x.count).sum::<u32>(), 859);

    let reports = japan.country_reports.as_ref().unwrap();
    let made = &reports.equipment_production;
    assert_eq!(
        (made.armor, made.fighter, made.artillery, made.infantry),
        (143.0, 184.0, 1959.0, 50459.0)
    );
    assert!(japan.major && !manchukuo.major);
    let report = reports.factories.last().unwrap();
    assert_eq!(report.date.game_fmt().to_string(), "1937.12.30.1");
    assert_eq!(report.factories, 79);

    let convoys = save.convoy_losses.convoys.last().unwrap();
    assert_eq!((convoys.month.year, convoys.month.month), (1938, 1));
    assert!(convoys.owner.is(b"CHI"));
    Ok(())
}

#[test]
fn test_hoi4_1_19_ironman_map_data() -> Result<(), Box<dyn Error>> {
    if TOKENS.is_empty() {
        return Ok(());
    }

    // Binary saves write province ids as quoted strings and state ids as
    // integers. Both must deserialize as ids.
    let file = utils::request_file("ironman-1.19.hoi4");
    let mut file = Hoi4File::from_file(file)?;
    let save = file.parse_save(&*TOKENS)?;
    assert_eq!(file.encoding(), Encoding::Binary);
    assert_eq!(save.player, Some("BHU".parse()?));
    assert_eq!(save.date.game_fmt().to_string(), "1941.2.13.17");
    assert_eq!(
        save.version.as_deref(),
        Some("Operation Postern v1.19.3.0.c01a (5632)")
    );

    let bhutan = save.country("BHU".parse()?).unwrap();
    assert_eq!(bhutan.capital, StateId::new(324));
    let ruling_party = bhutan
        .politics
        .as_ref()
        .and_then(|x| x.ruling_party.as_deref());
    assert_eq!(ruling_party, Some("neutrality"));

    let canada = save.country("CAN".parse()?).unwrap();
    assert_eq!(canada.cosmetic_tag.as_deref(), Some("CAN_UK"));

    let state = &save.states[&state(6)];
    assert_eq!(state.owner.map(|x| x.to_string()).as_deref(), Some("BEL"));
    assert_eq!(
        state.controller.map(|x| x.to_string()).as_deref(),
        Some("GER")
    );

    let mut provinces = save.weather.provinces.clone();
    provinces.sort_unstable();
    assert!(provinces.into_iter().map(ProvinceId::value).eq(1..=13413));

    assert!(save.provinces.contains_key(&province(2)));
    let province = &save.provinces[&province(10)];
    assert_eq!(
        province.controller.map(|x| x.to_string()).as_deref(),
        Some("GER")
    );

    let points = save.provinces.values().map(|x| x.victory_points);
    assert_eq!(points.sum::<u32>(), 6205);
    let dockyards = save.states.values().map(|x| x.buildings.dockyards.level);
    assert_eq!(dockyards.sum::<u32>(), 402);
    let start = save.start_date.unwrap();
    assert_eq!(start.game_fmt().to_string(), "1936.1.1.12");
    assert!(save.game_unique_id.is_some());
    let axis = &save
        .factions
        .iter()
        .find(|x| x.name.as_deref() == Some("Axis"));
    assert_eq!(axis.unwrap().color, Some([81, 78, 74]));
    let sunk = save.ship_losses.ships.last().unwrap();
    assert_eq!(sunk.date.game_fmt().to_string(), "1941.2.6.7");
    assert_eq!(sunk.country, "ENG".parse()?);
    assert_eq!(sunk.killer_country, Some("GER".parse()?));

    let date = |x: Option<Hoi4Date>| x.unwrap().game_fmt().to_string();
    let france = save.country("FRA".parse()?).unwrap();
    assert_eq!(date(france.diplomacy.capitulated_date), "1940.5.28.1");
    let germany = save.country("GER".parse()?).unwrap();
    assert_eq!(date(germany.diplomacy.faction_join_date), "1936.1.1.12");
    assert_eq!(germany.original_capital, StateId::new(64));
    assert_eq!(germany.fuel_status.max_fuel, 974_500.0);
    let divisions = germany.units.divisions.iter();
    assert_eq!(
        divisions.map(|x| x.army_manpower.need).sum::<u32>(),
        2_536_600
    );

    let england = save.country("ENG".parse()?).unwrap();
    let lines = england.production.military_lines.iter();
    let lines = lines.chain(&england.production.naval_lines);
    let missing: f64 = lines.flat_map(|x| &x.resources).map(|x| x.need).sum();
    assert_eq!(missing, 9.0);

    let file = utils::request_file("ironman-1.19.hoi4");
    let variables = Hoi4File::from_file(file)?.parse_variables("GER".parse()?, &*TOKENS)?;
    let variables = variables.unwrap();
    assert!(matches!(&variables[0].value, VariableValue::List(x) if x.len() == 2));
    let advisor = (variables.iter()).find(|x| x.name == "ger_ascended_advisor_1");
    assert_eq!(advisor.unwrap().value, VariableValue::Number(7.0));
    Ok(())
}

#[test]
fn test_hoi4_multiplayer() -> Result<(), Box<dyn Error>> {
    if TOKENS.is_empty() {
        return Ok(());
    }

    let file = utils::request_file("GER_1947_02_03_04.hoi4");
    let mut file = Hoi4File::from_file(file)?;
    let save = file.parse_save(&*TOKENS)?;
    assert_eq!(file.encoding(), Encoding::Binary);
    assert_eq!(save.player, Some("GER".parse()?));
    assert_eq!(save.date.game_fmt().to_string(), "1947.2.3.4");
    assert_eq!(
        save.version.as_deref(),
        Some("Musketeer v1.17.3.0.3a95 (f303)")
    );

    // Two users play GER together
    let players: Vec<_> = save
        .players()
        .map(|(tag, player)| (tag.unwrap().to_string(), player.user.clone()))
        .collect();
    assert_eq!(
        players,
        [
            ("GER", "MY_NAME_1"),
            ("ITA", "MY_NAME_2"),
            ("GER", "MY_NAME_3"),
        ]
        .map(|(tag, user)| (tag.to_string(), user.to_string()))
    );
    Ok(())
}

#[test]
fn test_skip_modern_fixed_point_in_nested_value() -> Result<(), Box<dyn Error>> {
    #[derive(Debug, Deserialize, PartialEq)]
    struct PlayerOnly {
        player: String,
    }

    const SAVE_VERSION: u16 = 0x3fff;
    const VERSION: u16 = 0x4003;
    const IGNORED: u16 = 0x4000;
    const VALUE: u16 = 0x4001;
    const PLAYER: u16 = 0x4002;

    let mut data = Vec::new();
    let version = b"Case Green v1.18.1.0.8549 (de98)";
    data.extend_from_slice(&VERSION.to_le_bytes());
    data.extend_from_slice(&0x000f_u16.to_le_bytes());
    data.extend_from_slice(&(version.len() as u16).to_le_bytes());
    data.extend_from_slice(version);
    // The New Order writes 7. That is lower than the 30 of the first version with
    // eight-byte numbers, so this number must not decide the size.
    data.extend_from_slice(&SAVE_VERSION.to_le_bytes());
    data.extend_from_slice(&0x000c_u16.to_le_bytes());
    data.extend_from_slice(&7_i32.to_le_bytes());
    data.extend_from_slice(&IGNORED.to_le_bytes());
    data.extend_from_slice(&0x0003_u16.to_le_bytes());
    data.extend_from_slice(&VALUE.to_le_bytes());
    data.extend_from_slice(&0x000d_u16.to_le_bytes());
    // The high four bytes begin with a CLOSE lexeme. A legacy four-byte skip
    // therefore terminates the ignored container early and desynchronizes.
    data.extend_from_slice(&[1, 2, 3, 4, 4, 0, 9, 9]);
    data.extend_from_slice(&0x0004_u16.to_le_bytes());
    data.extend_from_slice(&PLAYER.to_le_bytes());
    data.extend_from_slice(&0x000f_u16.to_le_bytes());
    data.extend_from_slice(&3_u16.to_le_bytes());
    data.extend_from_slice(b"USA");

    let resolver = [
        (SAVE_VERSION, "save_version"),
        (VERSION, "version"),
        (IGNORED, "ignored"),
        (VALUE, "value"),
        (PLAYER, "player"),
    ]
    .into_iter()
    .collect::<std::collections::HashMap<_, _>>();
    let mut deser = BinaryFormatDeserializer::from_slice(&data, Hoi4BinaryFormat::new(&resolver));
    let actual: PlayerOnly = deser.deserialize()?;
    assert_eq!(
        actual,
        PlayerOnly {
            player: "USA".into()
        }
    );
    Ok(())
}

/// The size of a number depends on the version, so a wrong guess would give
/// wrong values without an error.
#[test]
fn a_number_without_a_readable_game_version_is_an_error() -> Result<(), Box<dyn Error>> {
    const VERSION: u16 = 0x4000;
    const STABILITY: u16 = 0x4001;
    let resolver = HashMap::from([(VERSION, "version"), (STABILITY, "stability")]);
    let save = |version: &[u8]| {
        let mut data = b"HOI4bin".to_vec();
        for id in [VERSION, 0x0001, 0x000f, version.len() as u16] {
            data.extend_from_slice(&id.to_le_bytes());
        }
        data.extend_from_slice(version);
        for id in [STABILITY, 0x0001, 0x000d] {
            data.extend_from_slice(&id.to_le_bytes());
        }
        data.extend_from_slice(&50_000_i64.to_le_bytes());
        data
    };
    let melt = |data: &[u8]| {
        let mut out = Vec::new();
        let result = Hoi4File::from_slice(data)?.melt(MeltOptions::new(), &resolver, &mut out);
        result.map(|_| String::from_utf8(out).unwrap())
    };

    assert!(melt(&save(b"Case Green v1.18.1"))?.contains("stability=0.5"));
    let error = melt(&save(b"Case Green")).unwrap_err().to_string();
    assert!(error.contains("no game version"), "{error}");
    Ok(())
}

#[test]
fn test_normal_roundtrip() -> Result<(), Box<dyn Error>> {
    if TOKENS.is_empty() {
        return Ok(());
    }

    use std::io::Cursor;
    let file = utils::request_file("1.10-normal.hoi4");

    let mut file = Hoi4File::from_file(file)?;
    let mut out = Cursor::new(Vec::new());
    let options = MeltOptions::new().on_failed_resolve(hoi4save::FailedResolveStrategy::Error);
    file.melt(options, &*TOKENS, &mut out)?;

    let out = out.into_inner();
    let file = Hoi4File::from_slice(&out)?;
    let save: Hoi4Save = file.parse_save(&*TOKENS)?;

    assert_eq!(file.encoding(), Encoding::Plaintext);
    assert_eq!(save.player, Some("FRA".parse()?));
    assert_eq!(
        save.date.game_fmt().to_string(),
        String::from("1936.1.1.12")
    );
    Ok(())
}

#[test]
fn test_ironman_roundtrip() -> Result<(), Box<dyn Error>> {
    if TOKENS.is_empty() {
        return Ok(());
    }

    use std::io::Cursor;

    let file = utils::request_file("1.10-ironman.hoi4");
    let mut file = Hoi4File::from_file(file)?;
    let mut out = Cursor::new(Vec::new());
    let options = MeltOptions::new().on_failed_resolve(hoi4save::FailedResolveStrategy::Error);
    file.melt(options, &*TOKENS, &mut out)?;

    let out = out.into_inner();
    let hash = highway::HighwayHasher::default().hash256(&out);
    let checksum = format!(
        "{:016x}{:016x}{:016x}{:016x}",
        hash[0], hash[1], hash[2], hash[3]
    );
    assert_eq!(
        &checksum,
        "52d41bfbe0da90125e47a5d10543fc6be6b678ec7e0aced4894332ad748f062f"
    );

    let file = Hoi4File::from_slice(&out)?;
    let save: Hoi4Save = file.parse_save(&*TOKENS)?;

    assert_eq!(file.encoding(), Encoding::Plaintext);
    assert_eq!(save.player, Some("FRA".parse()?));
    assert_eq!(
        save.date.game_fmt().to_string(),
        String::from("1936.1.1.12")
    );
    Ok(())
}

#[test]
fn test_comp_bin_melt_checksum() -> Result<(), Box<dyn Error>> {
    if TOKENS.is_empty() {
        return Ok(());
    }

    use std::io::Cursor;

    let file = utils::request_file("comp_bin.hoi4");
    let mut file = Hoi4File::from_file(file)?;
    let mut out = Cursor::new(Vec::new());
    let options = MeltOptions::new().on_failed_resolve(hoi4save::FailedResolveStrategy::Error);
    file.melt(options, &*TOKENS, &mut out)?;

    let out = out.into_inner();
    let hash = highway::HighwayHasher::default().hash256(&out);
    let checksum = format!(
        "{:016x}{:016x}{:016x}{:016x}",
        hash[0], hash[1], hash[2], hash[3]
    );
    assert_eq!(
        &checksum,
        "8fbd2292046f67eb76aa50dcddc79aa75d8bee25ef7088c1aaff3d0882a48838"
    );
    Ok(())
}

#[test]
fn test_ironman_roundtrip_with_nulls() -> Result<(), Box<dyn Error>> {
    if TOKENS.is_empty() {
        return Ok(());
    }

    use std::io::Cursor;

    let file = utils::request_file("1.17-new-ironman-format.hoi4");
    let mut file = Hoi4File::from_file(file)?;
    let mut out = Cursor::new(Vec::new());
    let options = MeltOptions::new().on_failed_resolve(hoi4save::FailedResolveStrategy::Error);
    file.melt(options, &*TOKENS, &mut out)?;

    let out = out.into_inner();

    let file = Hoi4File::from_slice(&out)?;
    let save: Hoi4Save = file.parse_save(&*TOKENS)?;

    assert_eq!(file.encoding(), Encoding::Plaintext);
    assert_eq!(save.player, Some("USA".parse()?));
    assert_eq!(
        save.date.game_fmt().to_string(),
        String::from("1936.1.1.12")
    );
    Ok(())
}

#[test]
fn a_modded_save_names_its_mods_and_what_they_renamed() -> Result<(), Box<dyn Error>> {
    // In Kaiserreich, most factions have no name but only a template.
    let save = br#"HOI4txt
player="GER"
date=1941.9.13.18
player_countries={ "---"={ user="Player 1" } "---"={ user="Player 2" } }
mods={ "Kaiserreich" "Player-Led Peace Conferences" }
faction={ name="Nordic Council" template="faction_template_generic" members={ "SCA" } }
faction={ template="faction_template_reichspakt" members={ "GER" } }
countries={
    GER={
        focus={ }
        variables={ random={ 516221851 2 } targets^0=12.5 targets^num=1 }
        production={ military_lines={ resources={ steel={ 4.5 0 } none={ 0 0 } } } }
    }
    SCA={ capital=0 }
}
states={ 4={ name="Sachsen" buildings={ office_park={ level=3 } arms_factory={ level=2 } } } 5={ } }
provinces={ 6={ name="" victory_points=1 } }
"#;
    let tokens = HashMap::<u16, &str>::new();
    let parsed = Hoi4File::from_slice(save)?.parse_save(&tokens)?;
    assert_eq!(
        parsed.mods,
        ["Kaiserreich", "Player-Led Peace Conferences"].map(String::from)
    );
    // Either user can play the country of the save.
    assert!(parsed.players().map(|(tag, _)| tag).eq([None, None]));
    let factions = parsed.factions.iter();
    let factions: Vec<_> = factions
        .map(|x| {
            (
                x.name.as_deref(),
                x.template.as_deref(),
                x.members[0].as_str(),
            )
        })
        .collect();
    assert_eq!(
        factions,
        [
            (
                Some("Nordic Council"),
                Some("faction_template_generic"),
                "SCA"
            ),
            (None, Some("faction_template_reichspakt"), "GER"),
        ]
    );
    let capital = parsed.country("SCA".parse()?).unwrap().capital;
    assert_eq!(capital, None);
    let states = [4, 5].map(|id| parsed.states[&state(id)].name.as_deref());
    assert_eq!(states, [Some("Sachsen"), None]);
    assert_eq!(
        parsed.states[&state(4)].buildings.military_factories.level,
        2
    );
    assert_eq!(parsed.provinces[&province(6)].name, None);

    let variables = |tag: &str| {
        Hoi4File::from_reader(&save[..])?.parse_variables(tag.parse().unwrap(), &tokens)
    };
    let variable = |name: &str, value| Variable {
        name: String::from(name),
        value,
    };
    let expected = [
        variable("random", VariableValue::List(vec![516221851.0, 2.0])),
        variable("targets^0", VariableValue::Number(12.5)),
        variable("targets^num", VariableValue::Number(1.0)),
    ];
    assert_eq!(variables("GER")?.as_deref(), Some(&expected[..]));
    assert_eq!(variables("SCA")?, Some(Vec::new()));
    assert_eq!(variables("ZZZ")?, None);
    // A second read of the same file finds nothing, which must not look like a
    // country that does not exist.
    let mut file = Hoi4File::from_reader(&save[..])?;
    file.parse_save(&tokens)?;
    assert!(file.parse_variables("GER".parse()?, &tokens).is_err());
    Ok(())
}
