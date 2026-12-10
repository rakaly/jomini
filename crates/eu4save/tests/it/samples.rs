use crate::utils;
use eu4save::{
    file::{Eu4FileEntryName, Eu4FsFileKind},
    models::{CountryEvent, Meta, Regency, Rival},
    query::{
        BuildingConstruction, BuildingEvent, NationEvent, NationEventKind, NationEvents,
        PlayerHistory, Query,
    },
    Encoding, Eu4Date, Eu4File, MeltOptions, PdsDate, ProvinceId,
};
use highway::{HighwayHash, HighwayHasher};
use std::{collections::HashMap, error::Error};

#[test]
fn test_eu4_text() -> Result<(), Box<dyn Error>> {
    let file = utils::request_file("eng-txt.eu4");

    let file = Eu4File::from_file(file)?;
    let save = file.parse_save(&HashMap::<u16, &str>::new())?;

    assert_eq!(file.encoding(), Encoding::Text);
    assert_eq!(save.meta.player, "ENG");

    // Before 1.31, a regency council was named and flagged as a regent
    let CountryEvent::Monarch(council) =
        utils::history_ruler(&save, "HUN", "1444.11.10", "(Regency Council)")
    else {
        panic!("expected a monarch");
    };
    assert!(council.regent);
    assert_eq!(council.regency, None);

    let query = Query::from_save(save);
    let province_owners = query.province_owners();
    let nation_events = query.nation_events(&province_owners);
    let histories = query.player_histories(&nation_events);

    assert_eq!(query.starting_country(&histories), Some("ENG".parse()?));
    assert_eq!(query.players(), vec![]);
    let london = query
        .save()
        .game
        .provinces
        .get(&ProvinceId::from(236))
        .unwrap();
    assert_eq!(london.buildings.get("fort_15th"), Some(&true));
    assert_eq!(
        london.building_builders.get("fort_15th"),
        Some(&"ENG".parse()?)
    );

    let expected_histories = vec![PlayerHistory {
        history: NationEvents {
            initial: "ENG".parse().unwrap(),
            latest: "ENG".parse().unwrap(),
            stored: "ENG".parse().unwrap(),
            events: vec![],
        },
        is_human: true,
        player_names: Vec::new(),
    }];

    let reb_decision = query
        .country(&"REB".parse().unwrap())
        .unwrap()
        .decision_seed;
    assert_eq!(reb_decision, 684859145);

    let dan_rivals = &query.country(&"DAN".parse()?).unwrap().rivals;
    let start = Eu4Date::from_ymd(1444, 11, 11);
    assert_eq!(
        dan_rivals,
        &vec![
            Rival {
                country: "ENG".parse()?,
                date: start
            },
            Rival {
                country: "POL".parse()?,
                date: start
            },
            Rival {
                country: "MOS".parse()?,
                date: start
            },
        ]
    );

    assert_eq!(
        query.save().meta.date.iso_8601().to_string(),
        String::from("1444-12-04")
    );
    let inherit = query.inherit(&query.save_country(&"ENG".parse().unwrap()).unwrap());

    assert_eq!(inherit.subtotal, 6836);
    assert_eq!(inherit.inheritance_value, 80);
    assert_eq!(inherit.start_t0_year, 1464);
    assert_eq!(inherit.end_t0_year, 1538);
    assert_eq!(inherit.start_t1_year, 1539);
    assert_eq!(inherit.end_t1_year, 1543);
    assert_eq!(inherit.start_t2_year, 1444);
    assert_eq!(inherit.end_t2_year, 1463);

    assert_eq!(histories, expected_histories);

    let mut output = Vec::new();
    file.melt(MeltOptions::new(), HashMap::<u16, &str>::new(), &mut output)?;
    let checksum = HighwayHasher::default().hash256(output.as_slice());
    insta::assert_snapshot!(format!("{:016x}{:016x}{:016x}{:016x}", checksum[0], checksum[1], checksum[2], checksum[3]), @"30850b29ed85cde28d82e17d80bdea0f75dcca9cec40709bd53872f4924ad764");

    Ok(())
}

#[test]
fn test_eu4_compressed_text() -> Result<(), Box<dyn Error>> {
    let data = utils::request_file("eng.txt.compressed.eu4");
    let file = Eu4File::from_file(data)?;
    let save = file.parse_save(&HashMap::<u16, &str>::new())?;
    assert_eq!(file.encoding(), Encoding::TextZip);
    assert_eq!(save.meta.player, "ENG");

    Ok(())
}

#[test]
fn test_eu4_compressed_text_raw() -> Result<(), Box<dyn Error>> {
    let file = utils::request_file("eng.txt.compressed.eu4");
    let file = Eu4File::from_file(file)?;
    let zip = match file.kind() {
        Eu4FsFileKind::Zip(x) => x,
        _ => panic!("Expected zip file"),
    };

    let mut meta_entry = zip.get(Eu4FileEntryName::Meta)?;
    let meta: Meta = meta_entry.deserialize(HashMap::<u16, &str>::new())?;

    assert_eq!(file.encoding(), Encoding::TextZip);
    assert_eq!(meta.player, "ENG");
    Ok(())
}

#[test]
pub fn parse_multiplayer_saves() -> Result<(), Box<dyn Error>> {
    let data = utils::request_file("mp_Uesugi.eu4");
    let file = Eu4File::from_file(data)?;
    let save = file.parse_save(&HashMap::<u16, &str>::new())?;
    assert!(save.meta.multiplayer);

    let query = Query::from_save(save);

    let london = query
        .save()
        .game
        .provinces
        .get(&ProvinceId::from(236))
        .unwrap();
    let history = query.province_building_history(london);

    let marketplace_date = history
        .iter()
        .find(|x| x.building == "marketplace")
        .map(|x| x.date.game_fmt().to_string());
    assert_eq!(marketplace_date, Some(String::from("1506.5.25")));

    let fort_history: Vec<BuildingEvent> = history
        .iter()
        .filter(|x| x.building == "fort_15th")
        .cloned()
        .collect();
    let expected = vec![
        BuildingEvent {
            building: "fort_15th",
            date: Eu4Date::from_ymd(1444, 11, 11),
            action: BuildingConstruction::Constructed,
        },
        BuildingEvent {
            building: "fort_15th",
            date: Eu4Date::from_ymd(1476, 11, 2),
            action: BuildingConstruction::Destroyed,
        },
    ];

    assert_eq!(fort_history, expected);

    let stockholm = query
        .save()
        .game
        .provinces
        .get(&ProvinceId::from(1))
        .unwrap();
    let history2 = query.province_building_history(stockholm);
    assert_eq!(history2.iter().find(|x| x.building == "hre"), None);
    assert_eq!(history2.iter().find(|x| x.building == "is_city"), None);

    let province_owners = query.province_owners();
    let nation_events = query.nation_events(&province_owners);

    let byz = nation_events
        .iter()
        .find(|x| x.initial.as_str() == "BYZ")
        .unwrap();
    assert_eq!(
        byz,
        &NationEvents {
            initial: "BYZ".parse().unwrap(),
            latest: "BYZ".parse().unwrap(),
            stored: "NPL".parse().unwrap(),
            events: vec![NationEvent {
                date: Eu4Date::from_ymd(1540, 9, 15),
                kind: NationEventKind::Annexed
            }],
        }
    );

    let hsn = nation_events
        .iter()
        .find(|x| x.initial.as_str() == "HSN")
        .unwrap();
    assert_eq!(
        hsn,
        &NationEvents {
            initial: "HSN".parse().unwrap(),
            latest: "BYZ".parse().unwrap(),
            stored: "BYZ".parse().unwrap(),
            events: vec![
                NationEvent {
                    date: Eu4Date::from_ymd(1701, 7, 11),
                    kind: NationEventKind::TagSwitch("NPL".parse().unwrap()),
                },
                NationEvent {
                    date: Eu4Date::from_ymd(1706, 10, 20),
                    kind: NationEventKind::TagSwitch("BYZ".parse().unwrap()),
                }
            ],
        }
    );

    let qom = nation_events
        .iter()
        .find(|x| x.initial.as_str() == "QOM")
        .unwrap();
    assert_eq!(
        qom,
        &NationEvents {
            initial: "QOM".parse().unwrap(),
            latest: "PER".parse().unwrap(),
            stored: "PER".parse().unwrap(),
            events: vec![
                NationEvent {
                    date: Eu4Date::from_ymd(1480, 1, 20),
                    kind: NationEventKind::TagSwitch("PER".parse().unwrap()),
                },
                NationEvent {
                    date: Eu4Date::from_ymd(1577, 4, 20),
                    kind: NationEventKind::Annexed,
                }
            ],
        }
    );

    let npl = nation_events.iter().find(|x| x.initial.as_str() == "NPL");
    assert_eq!(None, npl);

    let player_histories = query.player_histories(&nation_events);
    let histories: HashMap<_, _> = player_histories
        .iter()
        .map(|p| (p.history.latest, p))
        .collect();

    assert_eq!(histories.get(&"NPL".parse()?), None);

    assert_eq!(
        histories.get(&"SAX".parse()?).unwrap(),
        &&PlayerHistory {
            history: NationEvents {
                initial: "SAX".parse().unwrap(),
                latest: "SAX".parse().unwrap(),
                stored: "SAX".parse().unwrap(),
                events: vec![NationEvent {
                    date: Eu4Date::from_ymd(1653, 11, 25),
                    kind: NationEventKind::Annexed,
                }],
            },
            is_human: false,
            player_names: vec![String::from("Hose")],
        }
    );

    assert_eq!(
        histories.get(&"GER".parse()?).unwrap(),
        &&PlayerHistory {
            history: NationEvents {
                initial: "HSA".parse().unwrap(),
                latest: "GER".parse().unwrap(),
                stored: "GER".parse().unwrap(),
                events: vec![
                    NationEvent {
                        date: Eu4Date::from_ymd(1598, 11, 8),
                        kind: NationEventKind::TagSwitch("WES".parse().unwrap()),
                    },
                    NationEvent {
                        date: Eu4Date::from_ymd(1603, 11, 29),
                        kind: NationEventKind::TagSwitch("HAN".parse().unwrap()),
                    },
                    NationEvent {
                        date: Eu4Date::from_ymd(1737, 7, 20),
                        kind: NationEventKind::TagSwitch("GER".parse().unwrap()),
                    }
                ],
            },
            is_human: true,
            player_names: vec![String::from("Doge of Venice (Taran)")],
        }
    );

    assert_eq!(
        histories.get(&"FRA".parse()?).unwrap(),
        &&PlayerHistory {
            history: NationEvents {
                initial: "SCO".parse().unwrap(),
                latest: "FRA".parse().unwrap(),
                stored: "FRA".parse().unwrap(),
                events: vec![
                    NationEvent {
                        date: Eu4Date::from_ymd(1533, 1, 25),
                        kind: NationEventKind::TagSwitch("IRE".parse().unwrap()),
                    },
                    NationEvent {
                        date: Eu4Date::from_ymd(1644, 1, 11),
                        kind: NationEventKind::TagSwitch("FRA".parse().unwrap()),
                    }
                ]
            },
            is_human: true,
            player_names: vec![String::from("TheOnlySimen"), String::from("Strawman")],
        }
    );

    let mut output = Vec::new();
    file.melt(MeltOptions::new(), HashMap::<u16, &str>::new(), &mut output)?;
    let checksum = HighwayHasher::default().hash256(output.as_slice());
    insta::assert_snapshot!(format!("{:016x}{:016x}{:016x}{:016x}", checksum[0], checksum[1], checksum[2], checksum[3]), @"797b0e57554f23295207de558dcb4822d5544cba90203c1376072749ec317356");

    Ok(())
}

#[test]
pub fn parse_overflowing_losses() -> Result<(), Box<dyn Error>> {
    let data = utils::request_file("losses.eu4");
    let file = Eu4File::from_file(data)?;
    let save = file.parse_save(&HashMap::<u16, &str>::new())?;
    let country_negative_loss = save
        .game
        .countries
        .iter()
        .any(|(_, c)| c.losses.members.iter().any(|l| l.is_negative()));
    assert!(country_negative_loss);

    // From 1.31, a regency council is unnamed and has a regency block
    let CountryEvent::Monarch(council) = utils::history_ruler(&save, "HUN", "1444.11.10", "")
    else {
        panic!("expected a monarch");
    };
    assert_eq!(council.regency, Some(Regency::default()));
    assert!(!council.regent);

    let CountryEvent::Monarch(regent) =
        utils::history_ruler(&save, "EPI", "1490.12.3", "Tiziana Pietromarchi")
    else {
        panic!("expected a monarch");
    };
    assert_eq!(
        regent.regency.as_ref().unwrap().estate.as_deref(),
        Some("estate_nobles")
    );

    let CountryEvent::MonarchHeir(heir) =
        utils::history_ruler(&save, "EPI", "1490.12.3", "Nikephoros III")
    else {
        panic!("expected a monarch heir");
    };
    assert_eq!(heir.regency, None);

    let CountryEvent::MonarchConsort(consort) =
        utils::history_ruler(&save, "TRA", "1568.2.23", "Isabela")
    else {
        panic!("expected a monarch consort");
    };
    assert_eq!(consort.regency.as_ref().unwrap().extend, Some(10));

    Ok(())
}

#[test]
fn test_missing_leader_activation_save() -> Result<(), Box<dyn Error>> {
    let file = utils::request_file("skan-cb25b0.eu4");
    let file = Eu4File::from_file(file)?;
    let save = file.parse_save(&HashMap::<u16, &str>::new())?;
    assert_eq!(file.encoding(), Encoding::Text);
    assert_eq!(save.meta.player, "NED");

    let none_activation: Vec<_> = save
        .game
        .countries
        .iter()
        .flat_map(|(_tag, country)| {
            country
                .history
                .events
                .iter()
                .filter_map(|(_date, event)| match event {
                    CountryEvent::Monarch(x) => x.leader.as_ref(),
                    CountryEvent::Leader(x) => Some(x),
                    _ => None,
                })
        })
        .filter(|x| x.activation.is_none())
        .collect();

    assert_eq!(none_activation.len(), 8);
    Ok(())
}

#[test]
fn test_handle_heavily_nested_events() {
    // There are some events that nests inside itself every time it fires. One such event is
    // "flavor_eng.9880" or the symposium event for great britain where every ten years the event
    // fires. https://eu4.paradoxwikis.com/English_events#Symposium
    let data = utils::request_file("HashMP_Game56_S7End.eu4");
    let file = Eu4File::from_file(data).unwrap();
    let _save = file.parse_save(&HashMap::<u16, &str>::new()).unwrap();
    assert_eq!(file.encoding(), Encoding::TextZip);
}

#[test]
fn test_paperman_text() -> Result<(), Box<dyn Error>> {
    let file = utils::request_file("paperman.eu4");
    let file = Eu4File::from_file(file).unwrap();
    let save = file.parse_save(&HashMap::<u16, &str>::new()).unwrap();
    assert_eq!(file.encoding(), Encoding::Text);
    assert_eq!(save.meta.player, "GER");
    Ok(())
}

#[test]
fn fix_crash_on_long_country_tag_debug_mode() {
    let file = std::fs::File::open("tests/it/fixtures/crash1.bin").unwrap();
    let file = Eu4File::from_file(file).unwrap();
    let _save = file.parse_save(&HashMap::<u16, &str>::new());
}

#[test]
fn test_eu4_japanese_text() -> Result<(), Box<dyn Error>> {
    let data = utils::request_file("mp_shift.eu4");
    let file = Eu4File::from_file(data)?;
    let save = file.parse_save(&HashMap::<u16, &str>::new())?;
    assert_eq!(file.encoding(), Encoding::TextZip);
    assert_eq!(save.meta.player, "TRE");
    assert_eq!(save.meta.displayed_country_name, "トレビゾンド");

    // The save name comes from the OS file name, so it is utf-8 instead of
    // EU4dll escaped
    assert_eq!(save.meta.save_game, "mp_グーラカーン1633_09_07.eu4");
    assert_eq!(save.game.players_countries[0], "くまねこ");

    // A Latin family name with a localized suffix: the escape does not start
    // the string
    let tre = &save
        .game
        .countries
        .iter()
        .find(|(tag, _)| tag.as_str() == "TRE")
        .unwrap()
        .1;
    let regiment = tre
        .armies
        .iter()
        .flat_map(|a| a.regiments.iter())
        .find(|r| r.name.starts_with("Choniades"))
        .unwrap();
    assert_eq!(regiment.name, "Choniadesの1st 傭兵歩兵");
    Ok(())
}

#[test]
fn test_eu4_modifier_sources() -> Result<(), Box<dyn Error>> {
    let data = utils::request_file("mp_shift.eu4");
    let file = Eu4File::from_file(data)?;
    let save = file.parse_save(&HashMap::<u16, &str>::new())?;
    let game = &save.game;
    let country = |tag: &str| {
        &game
            .countries
            .iter()
            .find(|(x, _)| x.as_str() == tag)
            .unwrap()
            .1
    };

    let tre = country("TRE");
    let hired: Vec<_> = tre.advisors.iter().map(|x| x.id).collect();
    assert_eq!(hired, vec![80938, 83840, 79680]);
    let inquisitor = utils::advisor(&save, 80938);
    assert_eq!(
        (inquisitor.kind.as_str(), inquisitor.skill),
        ("inquisitor", 3)
    );
    assert_eq!(inquisitor.hire_date, Some(Eu4Date::from_ymd(1655, 2, 22)));

    // Advisors from the history files are outside of a dated entry
    let artist = utils::advisor(&save, 876);
    assert_eq!((artist.name.as_str(), artist.skill), ("Jan van Eyck", 3));
    assert_eq!(
        (artist.hire_date, artist.cost_multiplier),
        (None, Some(0.5))
    );
    Ok(())
}
