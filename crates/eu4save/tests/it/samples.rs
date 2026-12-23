use crate::utils;
use eu4save::{
    file::{Eu4FileEntryName, Eu4FsFileKind, Eu4Modeller},
    models::{
        ControllerEvent, CountryEvent, CountryGovernment, Meta, Modifier, ProvinceEvent, Regency,
        Revolution, Rival, WarOutcome,
    },
    query::{
        BuildingConstruction, BuildingEvent, NationEvent, NationEventKind, NationEvents,
        PlayerHistory, Query,
    },
    CountryTag, Encoding, Eu4Date, Eu4File, MeltOptions, PdsDate, ProvinceId,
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

    let (_, papacy) = save
        .game
        .countries
        .iter()
        .find(|(tag, _)| tag.as_str() == "PAP")
        .unwrap();
    let capitals: Vec<_> = papacy
        .history
        .events
        .iter()
        .filter_map(|(date, event)| match event {
            CountryEvent::Capital(id) => Some((*date, *id)),
            _ => None,
        })
        .collect();
    let rome = ProvinceId::new(118);
    let expected = [
        ("1408.1.1", ProvinceId::new(114)),
        ("1414.8.6", rome),
        ("1444.11.11", ProvinceId::new(119)),
        ("1444.11.12", rome),
    ];
    let expected = expected.map(|(date, id)| (Eu4Date::parse(date).unwrap(), id));
    assert_eq!(capitals, expected);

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

    // The leader first
    let leagues: Vec<Vec<&str>> = (save.game.trade_leagues.iter())
        .map(|x| x.members.iter().map(|x| x.as_str()).collect())
        .collect();
    assert_eq!(
        leagues,
        [vec!["HSA", "RIG", "OLD", "MAG", "LUN", "BRE", "HAM"]]
    );

    let eng = "ENG".parse::<CountryTag>().unwrap();
    let (_, england) = (save.game.countries.iter())
        .find(|(tag, _)| *tag == eng)
        .unwrap();
    let richard = (england.history.events.iter())
        .find_map(|(_, event)| match event {
            CountryEvent::Leader(x) if x.name == "Richard Plantagenet" => Some(x),
            _ => None,
        })
        .unwrap();
    assert_eq!(
        (richard.fire, richard.shock, richard.maneuver, richard.siege),
        (2, 4, 3, 0)
    );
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

    // The start-date entry gives the actual owner. The next day's entry
    // just repeats the owner from the game's setup files.
    assert_eq!(utils::misowned_provinces(&query), vec![]);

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
pub fn province_owners_follow_native_tribes_that_move() -> Result<(), Box<dyn Error>> {
    let data = utils::request_file("mp_Uesugi.eu4");
    let file = Eu4File::from_file(data)?;
    let mut save = file.parse_save(&HashMap::<u16, &str>::new())?;

    // Both a migration and a revolt can record `controller = ---` without
    // an owner entry. After a migration the province is unowned. After a
    // revolt the owner regains control, recorded by a second entry.
    let date = Eu4Date::from_ymd(1800, 1, 1);
    let control = |tag| ProvinceEvent::Controller(ControllerEvent { tag });
    let moved = save.game.provinces.get_mut(&ProvinceId::from(236)).unwrap();
    moved.owner = None;
    moved.history.events.push((date, control(CountryTag::NONE)));
    let revolted = save.game.provinces.get_mut(&ProvinceId::from(1)).unwrap();
    let owner = revolted.owner.unwrap();
    let events = &mut revolted.history.events;
    events.push((date, control(CountryTag::NONE)));
    events.push((date.add_days(1), control(owner)));

    assert_eq!(utils::misowned_provinces(&Query::from_save(save)), vec![]);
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

    let CountryEvent::MonarchForeignHeir(elected) =
        utils::history_ruler(&save, "PLC", "1689.3.14", "August X")
    else {
        panic!("expected an elected monarch");
    };
    let poland = save
        .game
        .countries
        .iter()
        .find(|(tag, _)| tag.as_str() == "PLC");
    assert_eq!(
        poland.unwrap().1.monarch.as_ref().unwrap().id,
        elected.id.id
    );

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

    // Uncompressed saves have their own copy of the gamestate fields
    let game = &save.game;
    let celestial = game.celestial_empire.as_ref().unwrap();
    assert_eq!(celestial.imperial_influence, 98.42);
    assert_eq!(game.great_projects["hagia_sophia"].development_tier, 1);
    assert_eq!(game.revolution.as_ref().unwrap().target, None);

    let war = |name: &str| game.active_wars.iter().find(|x| x.name == name).unwrap();
    // JMB is a participant, but left
    let ayutthaya = war("Ayutthayan-Delian Imperialist War");
    assert_eq!(ayutthaya.participants[4].tag, "JMB");
    assert_eq!(ayutthaya.attackers, ["AYU"]);
    assert_eq!(ayutthaya.defenders, ["DLI", "MLC", "PGR"]);

    // All that are left of these wars is one of the sides
    let berry = war("Burgundian Conquest of Berry");
    assert!(berry.attackers.is_empty());
    assert_eq!(berry.defenders, ["FRA"]);
    let heresy = war("2nd Qara Qoyunlu Purge of Farsi Heresy");
    assert_eq!(heresy.attackers, ["PER", "SRV", "TAB"]);
    assert!(heresy.defenders.is_empty());
    assert_eq!(berry.outcome, None);

    let outcome = |name: &str| {
        let war = game.previous_wars.iter().find(|x| x.name == name).unwrap();
        war.outcome
    };
    assert_eq!(
        outcome("Vietnamese Purge of Cambodian Heresy"),
        Some(WarOutcome::WhitePeace)
    );
    assert_eq!(
        outcome("Air Conquest of Marghi"),
        Some(WarOutcome::AttackerWon)
    );
    assert_eq!(
        outcome("3rd Haixi Conquest of Korchin"),
        Some(WarOutcome::DefenderWon)
    );
    assert_eq!(outcome("Crusade for Granada"), None);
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
    let province = |id: u16| game.provinces.get(&ProvinceId::from(id)).unwrap();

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

    let expiry = |name: &str| {
        tre.modifiers
            .iter()
            .find(|x| x.modifier == name)
            .and_then(|x| x.date)
    };
    assert_eq!(
        expiry("tre_komnenian_restoration3"),
        Some(Eu4Date::from_ymd(-1, 1, 1))
    );
    assert_eq!(
        expiry("talented_architect"),
        Some(Eu4Date::from_ymd(1671, 10, 29))
    );
    assert_eq!(
        tre.active_age_abilities,
        vec!["ab_adm_efficiency", "ab_yearly_absolutism"]
    );
    assert_eq!(tre.active_disasters, vec!["court_and_country"]);
    assert_eq!(tre.naval_doctrine.as_deref(), Some("naval_tactica"));
    assert_eq!(tre.patriarch_authority, 0.3);
    // The third icon (Pancreator), and the goods wine and glass
    assert_eq!(tre.current_icon, Some(2));
    assert_eq!(country("ITA").traded_bonus, vec![2, 27]);
    let rus = country("RUS").active_relations.iter();
    let truces: Vec<_> = rus.filter(|x| x.1.truce).map(|x| x.0.as_str()).collect();
    assert_eq!(truces, ["KOR", "MNG", "MIN", "QIC"]);
    assert_eq!(
        tre.hidden_flags[0],
        (String::from("has_won_war"), Eu4Date::from_ymd(1660, 11, 27))
    );
    let mechanics = &tre.government.as_ref().unwrap().mechanics;
    assert_eq!(mechanics.len(), 1);
    assert_eq!(
        mechanics[0].mechanic_type,
        "hessian_militarization_mechanic"
    );
    assert_eq!(mechanics[0].powers[0].0, "hessian_militarization");
    assert_eq!(mechanics[0].powers[0].1.power, 0.726);

    // Sources of the other religions, governments and estates
    let fervor = country("HUN").fervor.as_ref().unwrap();
    assert_eq!(
        (fervor.value, &fervor.actives[..]),
        (1.819, &["fervor_trade".to_string()][..])
    );
    assert_eq!(
        country("MGE").secondary_religion.as_deref(),
        Some("vajrayana")
    );
    assert_eq!(
        country("AZT").active_religious_reform,
        vec![(String::from("nahuatl_reforms"), vec![1, 1, 1, 1, 0])]
    );
    let harmonized: Vec<_> = country("MNG")
        .harmonized_religions
        .iter()
        .map(|&x| game.religions[usize::from(x)].0.as_str())
        .collect();
    assert_eq!(harmonized, vec!["mahayana", "vajrayana", "buddhism"]);
    let ancestor = &country("KIO").ancestors[0];
    assert_eq!(ancestor.name, "Kowahtough Lakmiut");
    assert_eq!(
        ancestor.personality.as_deref(),
        Some("ancestor_well_connected_personality")
    );
    let factions: Vec<_> = country("RAG")
        .factions
        .iter()
        .map(|x| (x.kind.as_str(), x.influence))
        .collect();
    assert_eq!(
        factions,
        vec![
            ("mr_aristocrats", 26.146),
            ("mr_traders", 34.404),
            ("mr_guilds", 39.45)
        ]
    );
    assert_eq!(
        country("QAS").religious_school.as_deref(),
        Some("hanafi_school")
    );
    assert_eq!(country("MAJ").personal_deity.as_deref(), Some("ganga"));
    assert_eq!(country("KBO").fetishist_cult.as_deref(), Some("roog_cult"));
    assert_eq!(country("MNG").harmonized_religion_groups, vec![5]);
    assert_eq!(country("AYU").karma, 2.532);
    assert_eq!(country("GRA").piety, 0.95);
    assert_eq!(country("KOR").harmony, 97.5);
    assert_eq!(country("ZAP").doom, 12.468);
    assert_eq!(country("CSU").authority, 86.51);
    assert_eq!(country("IRE").native_policy, Some(2));
    let swe = country("SWE");
    assert_eq!(swe.num_expanded_administration, 8);
    assert_eq!(swe.queen.as_ref().unwrap().id, 19850);
    let estates = &country("NOR").estates;
    let church = estates.iter().find(|x| x._type == "estate_church").unwrap();
    assert_eq!(church.loyalty_modifiers[0].value, -5.0);
    assert!(tre
        .variables
        .contains(&(String::from("consort_admVar"), 5.0)));

    let por = country("POR").parliament.as_ref().unwrap();
    let issue = por.active_parliament_issue.as_ref().unwrap();
    assert_eq!(issue.which, "grant_consessions_to_the_burghers");
    let nor = country("NOR").parliament.as_ref().unwrap();
    assert_eq!(
        nor.enacted_parliament_issue.as_deref(),
        Some("administrative_reform")
    );
    let seat = province(2412).seat_in_parliament.as_ref().unwrap();
    assert_eq!(
        (seat.back, seat.bribe.as_deref()),
        (true, Some("gain_corruption"))
    );

    assert_eq!(province(2986).nationalism, 10);

    // Rome is owned by the Papal State, so its other modifiers aren't in effect
    let rome = province(118);
    assert!(rome
        .triggered_modifiers
        .contains(&String::from("catholic_rome")));
    assert_eq!(rome.applied_triggered_modifiers, vec!["religious_center"]);

    let jerusalem = province(379);
    assert_eq!(jerusalem.great_projects, vec!["holy_city_jerusalem"]);
    assert_eq!(
        jerusalem.triggered_modifiers,
        vec!["jerusalem_held", "promised_land_modifier"]
    );
    let monument = &game.great_projects["holy_city_jerusalem"];
    assert_eq!(monument.province, Some(ProvinceId::from(379)));
    assert_eq!(monument.development_tier, 1);

    let states = game.map_area_data["aragon_area"].state.as_ref().unwrap();
    let state = |tag: &str| states.country_states.iter().find(|x| x.country == tag);
    let ara = state("ARA").unwrap();
    assert_eq!(ara.holy_order.as_deref(), Some("benedictines"));
    let edict = state("CAS").unwrap().active_edict.as_ref().unwrap();
    assert_eq!(edict.which, "edict_protect_trade");
    assert_eq!(edict.date, Eu4Date::from_ymd(1555, 10, 1));

    let livonia = game.map_area_data["livonia_area"].state.as_ref().unwrap();
    assert_eq!(livonia.country_states[0].country, "RUS");
    assert!(livonia.country_states[0].has_state_patriarch);

    let papacy = game.religion_instance_data["catholic"].papacy.as_ref();
    let papacy = papacy.unwrap();
    assert_eq!(papacy.golden_bull.as_deref(), Some("praeclara_carissimi"));
    assert_eq!(papacy.crusade_target, None);
    assert_eq!(game.revolution.as_ref().unwrap().target, None);

    let sikhism = &game.religion_instance_data["sikhism"];
    assert_eq!(sikhism.current_guru.as_deref(), Some("guru_tegh_bahadur"));

    let celestial = game.celestial_empire.as_ref().unwrap();
    assert_eq!(celestial.emperor, Some("MNG".parse()?));
    assert_eq!(celestial.imperial_influence, 55.98);
    assert_eq!(celestial.decree.decree_name, None);

    let federation = |tag: &str| country(tag).native.as_ref().unwrap().federation.as_ref();
    let sioux = federation("SIO").unwrap();
    assert_eq!(sioux.members, ["SIO", "ASI", "KIO"]);
    assert_eq!(
        sioux.advancements,
        [
            "joint_grain_depots",
            "united_resistance",
            "unified_warbands",
            "pax_americana",
            "shared_knowledge",
            "chartered_settlements",
            "mutual_trust",
        ]
    );
    assert!(federation("ASI").is_none());
    Ok(())
}

fn deserialize_text<T: serde::de::DeserializeOwned>(data: &str) -> T {
    Eu4Modeller::from_reader(data.as_bytes(), HashMap::<u16, &str>::new())
        .with_encoding(Encoding::Text)
        .deserialize()
        .unwrap()
}

#[test]
fn test_eu4_modifier_without_date() {
    let modifier: Modifier = deserialize_text("modifier=\"SYR_rp_modifier\"");
    assert_eq!(modifier.modifier, "SYR_rp_modifier");
    assert_eq!(modifier.date, None);
}

#[test]
fn test_eu4_government_mechanic_skips_scalars() {
    let government: CountryGovernment = deserialize_text(
        "government=monarchy mechanic_type={ mechanic_type=a_mechanic enabled=yes count=1 some_power={ power=1.5 frozen=yes } }",
    );
    let mechanic = &government.mechanics[0];
    assert_eq!(mechanic.mechanic_type, "a_mechanic");
    let [(name, power)] = mechanic.powers.as_slice() else {
        panic!("expected a power: {:?}", mechanic.powers);
    };
    assert_eq!(name, "some_power");
    assert_eq!((power.power, power.frozen), (1.5, true));
}

#[test]
fn test_eu4_revolution_target() {
    let revolution: Revolution =
        deserialize_text("has_first_revolution_started=yes\nrevolution_target=USA");
    assert_eq!(revolution.target, Some("USA".parse().unwrap()));
}
