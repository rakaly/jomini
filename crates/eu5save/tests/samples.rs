use arena_serde::ArenaDeserialize;
use eu5save::{
    BasicTokenResolver, Eu5BinaryDeserialization, Eu5File, Eu5Melt, Eu5TextMelt, MeltOptions,
    ReaderAt, SaveDataKind, SaveResolver,
    models::{
        CountryId, CountryName, DiplomaticRelation, DiplomaticRelationKind, Gamestate, GoodAmounts,
        IntegrationState, MaintenanceKind, PopulationChangeCause, WarLossCause, WarSide,
        ZipPrelude,
    },
};
use highway::HighwayHash;
use jomini::binary::TokenResolver;
use rstest::rstest;
use serde::Deserialize;
use std::{
    collections::{BTreeMap, HashMap, HashSet},
    io::{BufWriter, Read, Seek},
    sync::LazyLock,
};

mod utils;

#[derive(Debug, PartialEq, Deserialize)]
struct TestGamestate {
    metadata: TestMetadata,
}

#[derive(Debug, PartialEq, Deserialize)]
struct TestMetadata {
    playthrough_id: String,
}

fn hash_read(mut reader: impl std::io::Read) -> String {
    with_hasher(|writer| {
        std::io::copy(&mut reader, writer).unwrap();
    })
}

fn with_hasher(mut func: impl FnMut(&mut highway::HighwayHasher)) -> String {
    let hasher = highway::HighwayHasher::new(highway::Key::default());
    let mut writer = BufWriter::with_capacity(0x8000, hasher);
    func(writer.get_mut());
    let result = writer.into_inner().unwrap().finalize256();
    format!(
        "0x{:016x}{:016x}{:016x}{:016x}",
        result[0], result[1], result[2], result[3]
    )
}

fn create_test_resolver() -> BasicTokenResolver {
    // Create a resolver with specific token mappings needed for the test
    let tokens = b"0x9de metadata\n0x96e playthrough_id\n";
    BasicTokenResolver::from_text_lines(tokens.as_slice()).expect("failed to create resolver")
}

fn text_api_assertions<R: ReaderAt>(data: &[u8], mut save: Eu5File<R>) {
    assert_eq!(save.header().header_len(), 24);
    assert_eq!(save.header().metadata_len(), 321394);
    assert_eq!(save.header().kind(), eu5save::SaveHeaderKind::Text);
    assert!(save.header().kind().is_text());

    let expected_metadata = TestGamestate {
        metadata: TestMetadata {
            playthrough_id: String::from("7f9ee4fa-1ab6-4c05-87f4-e11700302fdf"),
        },
    };

    let melted_hash = {
        // We know this is uncompressed text:
        let eu5save::JominiFileKind::Uncompressed(SaveDataKind::Text(txt)) = save.kind_mut() else {
            panic!("expected uncompressed text save");
        };

        with_hasher(|hasher| {
            (&*txt).melt(hasher).unwrap();
        })
    };

    // verify the metadata is extracted as expected
    let meta_kind = save.meta().unwrap();

    // Extract the text metadata
    let eu5save::SaveMetadataKind::Text(mut text_meta) = meta_kind else {
        panic!("expected text metadata");
    };

    // Verify we can read the raw metadata bytes
    let mut buf = Vec::new();
    text_meta.read_to_end(&mut buf).unwrap();
    assert!(buf.starts_with(b"metadata={"));
    assert!(buf.ends_with(b"}\n"));
    let meta_hash = hash_read(buf.as_slice());
    let input_hash =
        hash_read(&data[save.header().header_len()..][..save.header().metadata_len() as usize]);
    assert_eq!(meta_hash, input_hash);

    // Verify we can melt the metadata
    let meta_kind = save.meta().unwrap();
    let eu5save::SaveMetadataKind::Text(mut text_meta) = meta_kind else {
        panic!("expected text metadata");
    };

    let melted_meta_hash = with_hasher(|hasher| {
        Eu5TextMelt::melt(&mut text_meta, hasher).unwrap();
    });

    // The melted metadata should match the input metadata bytes
    let expected_meta_hash =
        hash_read(&data[..save.header().header_len() + save.header().metadata_len() as usize]);
    assert_eq!(melted_meta_hash, expected_meta_hash);

    // Verify that one can deserialize the metadata
    let eu5save::SaveMetadataKind::Text(mut text_meta) = save.meta().unwrap() else {
        panic!("expected text metadata");
    };

    let metadata: TestGamestate = text_meta.deserializer().deserialize().unwrap();
    assert_eq!(metadata, expected_metadata);

    let eu5save::JominiFileKind::Uncompressed(SaveDataKind::Text(txt)) = save.kind() else {
        panic!("expected uncompressed text save");
    };

    // We can deserialize plaintext without the need for a resolver
    let metadata: TestGamestate = txt.deserializer().deserialize().unwrap();
    assert_eq!(metadata, expected_metadata);

    // Next we verify that the gamestate can be read, melted, and deserialized.
    let eu5save::SaveContentKind::Text(mut txt_gamestate) = save.gamestate().unwrap() else {
        panic!("expected text gamestate");
    };

    let gamestate_hash = hash_read(&mut txt_gamestate);
    let eu5save::SaveContentKind::Text(mut txt_gamestate) = save.gamestate().unwrap() else {
        panic!("expected text gamestate");
    };
    let gamestate_metadata: TestGamestate = txt_gamestate.deserializer().deserialize().unwrap();
    assert_eq!(gamestate_metadata, expected_metadata);

    let kind_hash = hash_read(&mut txt.body().cursor());

    assert_eq!(gamestate_hash, kind_hash);
    assert_eq!(
        kind_hash,
        "0x26aa929f22223bad98ab51f252bfd199b2cb7f9615ecb75f3faeda11589dcb3e"
    );

    // The melted output of a text uncompressed save should match input bytes.
    // (And if it matches input bytes then we know that melted output will have
    // the same parsing behavior).
    let input_hash = hash_read(data);
    assert_eq!(input_hash, melted_hash);
    assert_eq!(
        input_hash,
        "0x5435496fab3f477cc14d3702a3fb67d9be9f30c61865df503400dc4f3c7ed103"
    );
}

fn binary_api_assertions<R: ReaderAt>(mut save: Eu5File<R>, resolver: &BasicTokenResolver) {
    assert_eq!(save.header().header_len(), 24);
    assert!(save.header().kind().is_binary());

    let expected_metadata = TestGamestate {
        metadata: TestMetadata {
            playthrough_id: String::from("27a85fde-a436-485c-bf66-609af9fb64dc"),
        },
    };

    let melted_output = {
        // Melt the binary save to text and verify the result
        let eu5save::JominiFileKind::Zip(zip) = save.kind_mut() else {
            panic!("expected compressed binary save");
        };

        let mut melted_output = Vec::new();
        let melt_options = MeltOptions::default();
        (&*zip)
            .melt(melt_options, resolver, &mut melted_output)
            .unwrap();
        melted_output
    };

    // Verify the metadata is extracted as expected and is binary
    let eu5save::SaveMetadataKind::Binary(mut binary_meta) = save.meta().unwrap() else {
        panic!("expected binary metadata");
    };

    // Verify we can deserialize the metadata
    let metadata: TestGamestate = binary_meta.deserializer(resolver).deserialize().unwrap();
    assert_eq!(metadata, expected_metadata);

    // Verify that we can Read the metadata
    let eu5save::SaveMetadataKind::Binary(binary_meta) = save.meta().unwrap() else {
        panic!("expected binary metadata");
    };
    let mut reader = jomini::binary::TokenReader::new(binary_meta);
    assert!(reader.next().unwrap().is_some());

    // Verify we can melt the metadata
    let eu5save::SaveMetadataKind::Binary(mut binary_meta) = save.meta().unwrap() else {
        panic!("expected binary metadata");
    };
    let mut melted_metadata = Vec::new();
    let melt_options = MeltOptions::default();
    binary_meta
        .melt(melt_options, resolver, &mut melted_metadata)
        .unwrap();

    // Verify melted metadata can be re-parsed as text
    let melted_meta_save =
        Eu5File::from_slice(melted_metadata.as_slice()).expect("failed to parse melted metadata");
    assert!(melted_meta_save.header().kind().is_text());

    // Verify the melted metadata content starts with "metadata={"
    assert!(
        melted_metadata[melted_meta_save.header().header_len()..].starts_with(b"metadata={"),
        "melted metadata should start with 'metadata={{'"
    );

    let eu5save::SaveMetadataKind::Text(_) = melted_meta_save.meta().unwrap() else {
        panic!("melted metadata should be text format");
    };

    // Verify that we can deserialize the gamestate
    let eu5save::SaveContentKind::Binary(mut bin_gamestate) = save.gamestate().unwrap() else {
        panic!("expected binary gamestate");
    };

    let gamestate_metadata: TestGamestate =
        bin_gamestate.deserializer(resolver).deserialize().unwrap();
    assert_eq!(gamestate_metadata, expected_metadata);

    // Verify that we can Read the gamestate
    let eu5save::SaveContentKind::Binary(bin_gamestate) = save.gamestate().unwrap() else {
        panic!("expected binary gamestate");
    };
    let mut reader = jomini::binary::TokenReader::new(bin_gamestate);
    while reader.next().unwrap().is_some() {}

    // Parse the melted output as a new Eu5File and verify it's text
    let melted_save =
        Eu5File::from_slice(melted_output.as_slice()).expect("failed to parse melted save");

    assert!(melted_save.header().kind().is_text());
    let eu5save::JominiFileKind::Uncompressed(SaveDataKind::Text(_)) = melted_save.kind() else {
        panic!("expected melted save to be uncompressed text");
    };

    // Verify the melted body starts with "metadata={"
    assert!(
        melted_output[melted_save.header().header_len()..].starts_with(b"metadata={"),
        "melted output should start with 'metadata={{'"
    );
}

#[test]
fn test_txt_api() {
    let mut file = utils::request_file("debug-1.0.eu5");
    let mut data = Vec::new();
    file.read_to_end(&mut data).unwrap();
    let save = Eu5File::from_slice(data.as_slice()).unwrap();
    text_api_assertions(data.as_slice(), save);

    file.seek(std::io::SeekFrom::Start(0)).unwrap();
    let save = Eu5File::from_file(file).expect("failed to parse save from file");
    text_api_assertions(data.as_slice(), save);
}

#[test]
fn test_binary_api() {
    let resolver = create_test_resolver();
    let mut file = utils::request_file("ironman-1.0.eu5");
    let mut data = Vec::new();
    file.read_to_end(&mut data).expect("failed to read file");
    file.seek(std::io::SeekFrom::Start(0))
        .expect("failed to seek file");
    let save = Eu5File::from_file(file).expect("failed to parse save from file");
    binary_api_assertions(save, &resolver);

    let save = Eu5File::from_slice(data.as_slice()).expect("failed to parse save from slice");
    binary_api_assertions(save, &resolver);
}

static TOKENS: LazyLock<BasicTokenResolver> = LazyLock::new(|| {
    let file_data = pdx_fixtures::tokens("eu5");
    let resolver = BasicTokenResolver::from_text_lines(file_data.as_slice()).unwrap();
    if resolver.is_empty() {
        eprintln!("EU5 binary tokens not loaded");
    } else {
        eprintln!("EU5 binary tokens loaded");
    }
    resolver
});

fn can_deserialize_meta(file: &Eu5File<impl ReaderAt>) {
    let resolver = &*TOKENS;
    let bump = arena_serde::Arena::new();
    match file.meta().unwrap() {
        eu5save::SaveMetadataKind::Text(mut txt) => {
            ZipPrelude::deserialize_in_arena(&mut txt.deserializer(), &bump)
                .expect("failed to deserialize text metadata");
        }
        eu5save::SaveMetadataKind::Binary(mut bin) => {
            // Skip deserialization if we don't have tokens
            if resolver.is_empty() {
                return;
            }
            ZipPrelude::deserialize_in_arena(&mut bin.deserializer(resolver), &bump)
                .expect("failed to deserialize binary metadata");
        }
    }
}

type GamestateAssertions = fn(&Gamestate<'_>);

fn can_deserialize_gamestate(
    file: &Eu5File<impl ReaderAt>,
    assertions: Option<GamestateAssertions>,
) {
    let resolver = &*TOKENS;
    let bump = arena_serde::Arena::new();
    let save = match file.gamestate().unwrap() {
        eu5save::SaveContentKind::Text(mut txt) => {
            Gamestate::deserialize_in_arena(&mut txt.deserializer(), &bump)
                .expect("failed to deserialize text gamestate")
        }
        eu5save::SaveContentKind::Binary(mut bin) => {
            // Skip deserialization if we don't have tokens
            if resolver.is_empty() {
                return;
            }
            let save_resolver =
                SaveResolver::from_file(file, resolver).expect("failed to create save resolver");
            Gamestate::deserialize_in_arena(&mut bin.deserializer(&save_resolver), &bump)
                .expect("failed to deserialize binary gamestate")
        }
    };

    if let Some(assertions) = assertions {
        assertions(&save);
    }
}

fn assert_milan_1_4_buildings(save: &Gamestate<'_>) {
    let buildings = save.building_manager.database;
    assert_eq!(buildings.len(), 127916);
    assert_eq!(
        buildings
            .iter()
            .map(|b| b.production_methods.len())
            .sum::<usize>(),
        132623,
    );
    assert_eq!(
        buildings
            .iter()
            .filter(|b| b.production_methods.len() == 2)
            .count(),
        4707,
    );
    let jewelry = buildings
        .iter()
        .find(|b| b.kind.to_str() == "jewelry_guild" && b.location.value() == 125)
        .expect("jewelry guild exists in the 1.4 save");
    let methods: Vec<_> = jewelry
        .production_methods
        .iter()
        .map(|m| m.to_str())
        .collect();
    assert_eq!(methods, ["silver_base", "gems_enhancement"]);
    assert_eq!(jewelry.employed, 0.0);
}

/// Since 1.3, saves do not record the game's estimate of tax and trade
/// income, so the top ranked countries must get it from last month's ledger.
fn assert_ledger_tax_and_trade_income(save: &Gamestate<'_>) {
    let top_ranked: Vec<_> = save
        .countries
        .iter()
        .filter_map(|entry| entry.data())
        .filter(|country| (1..=10).contains(&country.great_power_rank))
        .collect();
    assert_eq!(top_ranked.len(), 10);
    for country in top_ranked {
        assert_eq!(country.estimated_monthly_income_trade_and_tax, None);
        assert!(country.monthly_tax_and_trade_income() > 0.0);
    }
}

/// Sums production records by good.
fn goods_by_name<'a>(records: impl Iterator<Item = GoodAmounts<'a>>) -> BTreeMap<&'a str, f64> {
    let mut result = BTreeMap::new();
    for (good, amount) in records.flatten() {
        *result.entry(good.to_str()).or_insert(0.0) += amount;
    }
    result
}

/// Countries that own no location, split by whether they own a building.
fn countries_without_locations(save: &Gamestate<'_>) -> (HashSet<CountryId>, HashSet<CountryId>) {
    let owners: HashSet<_> = save.locations.iter().map(|e| e.location().owner).collect();
    let builders: HashSet<_> = save
        .building_manager
        .database
        .iter()
        .map(|b| b.owner)
        .collect();
    let (with_buildings, without_buildings) = save
        .countries
        .iter()
        .map(|entry| entry.id())
        .filter(|id| !owners.contains(id))
        .partition(|id| builders.contains(id));
    (with_buildings, without_buildings)
}

/// Checks that hold in saves of any version.
fn assert_production_records(save: &Gamestate<'_>) {
    let provinces: HashSet<u32> = save
        .provinces
        .database
        .iter()
        .map(|(key, _)| *key)
        .collect();
    let mut raw_materials: HashMap<u32, HashSet<&str>> = HashMap::new();
    let mut workers: HashMap<u32, f64> = HashMap::new();
    for entry in save.locations.iter() {
        let location = entry.location();
        let Some(province) = location.province else {
            continue;
        };
        assert!(provinces.contains(&province), "no province {province}");
        if let Some(good) = &location.raw_material {
            raw_materials
                .entry(province)
                .or_default()
                .insert(good.to_str());
        }
        if let Some(stats) = &location.population.pop_stats {
            *workers.entry(province).or_default() +=
                stats.laborers.employed_in_rgo + stats.slaves.employed_in_rgo;
        }
    }

    // A province makes only the raw materials of its locations, with workers.
    let mut producing = 0;
    for (key, province) in save.provinces.database.iter() {
        let Some(goods) = province.as_ref().and_then(|p| p.last_month_produced) else {
            continue;
        };
        for (good, _) in goods {
            let good = good.to_str();
            let raw = raw_materials.get(key).is_some_and(|r| r.contains(good));
            assert!(
                raw,
                "province {key} made {good}, which none of its locations has"
            );
        }
        if !goods.is_empty() {
            producing += 1;
            assert!(
                workers.get(key).is_some_and(|w| *w > 0.0),
                "province {key} has no workers"
            );
        }
    }
    assert!(producing > 0, "provinces record production");

    // Buildings count for their owner, not for the owner of their location.
    let (builders, _) = countries_without_locations(save);
    let made = goods_by_name(
        save.countries
            .iter()
            .filter(|entry| builders.contains(&entry.id()))
            .filter_map(|entry| entry.data()?.last_month_produced),
    );
    assert!(
        made.values().sum::<f64>() > 0.0,
        "countries record their buildings"
    );
}

/// Since 1.4, markets split production by source, which the records add up to
/// good by good.
fn assert_milan_1_4_production(save: &Gamestate<'_>) {
    assert_production_records(save);

    let mut sources: HashMap<&str, BTreeMap<&str, f64>> = HashMap::new();
    for (_, market) in save.market_manager.database.iter_with_id() {
        for good in market.goods {
            for (source, amount) in good.production_supplied {
                let goods = sources.entry(source.to_str()).or_default();
                *goods.entry(good.good.to_str()).or_insert(0.0) += amount;
            }
        }
    }
    let source = |name: &str| sources.get(name).cloned().unwrap_or_default();
    let assert_same = |made: &BTreeMap<&str, f64>, recorded: &BTreeMap<&str, f64>, what: &str| {
        assert!(!recorded.is_empty(), "markets record {what}");
        for good in made.keys().chain(recorded.keys()) {
            let made = made.get(good).copied().unwrap_or_default();
            let recorded = recorded.get(good).copied().unwrap_or_default();
            assert!(
                (made - recorded).abs() <= 1e-6 * recorded.max(1.0),
                "{what} made {made} {good}, markets recorded {recorded}"
            );
        }
    };

    let provinces = goods_by_name(
        save.provinces
            .database
            .iter()
            .filter_map(|(_, province)| province.as_ref()?.last_month_produced),
    );
    assert_same(&provinces, &source("RawMaterials"), "provinces");

    // Countries that no longer exist keep records that markets no longer count.
    let (_, gone) = &countries_without_locations(save);
    let records = |gone_only: bool| {
        goods_by_name(
            save.countries
                .iter()
                .filter(move |entry| gone.contains(&entry.id()) == gone_only)
                .filter_map(|entry| entry.data()?.last_month_produced),
        )
    };
    let mut expected = source("RawMaterials");
    for (good, amount) in source("Buildings") {
        *expected.entry(good).or_insert(0.0) += amount;
    }
    assert_same(&records(false), &expected, "countries");
    assert!(
        records(true).values().sum::<f64>() > 0.0,
        "gone countries keep records"
    );

    // Subsistence goods are the same share of the unemployed peasants of every
    // market, also where tribesmen outnumber them: tribesmen make none.
    let mut peasants = HashMap::new();
    for entry in save.locations.iter() {
        let location = entry.location();
        if let (Some(market), Some(stats)) = (location.market, &location.population.pop_stats) {
            *peasants.entry(market).or_insert(0.0) += stats.peasants.unemployed;
        }
    }
    let shares: Vec<f64> = save
        .market_manager
        .database
        .iter_with_id()
        .filter_map(|(id, market)| {
            let base: f64 = market
                .goods
                .iter()
                .flat_map(|good| good.production_supplied.iter())
                .filter(|(source, _)| source.to_str() == "Base")
                .map(|(_, amount)| amount)
                .sum();
            let peasants = peasants.get(&id).copied().unwrap_or_default();
            assert!(
                base == 0.0 || peasants > 0.0,
                "market {id:?} has no peasants"
            );
            (base > 1.0).then(|| base / peasants)
        })
        .collect();
    assert!(shares.len() > 10, "markets make subsistence goods");
    for share in &shares {
        assert!(
            (share - shares[0]).abs() < 1e-2 * shares[0],
            "{share} != {}",
            shares[0]
        );
    }
}

/// The open term of a country names its ruler, and the character is there.
fn assert_rulers(save: &Gamestate<'_>) {
    let landed: HashSet<_> = save.locations.iter().map(|e| e.location().owner).collect();
    let (mut rulers, mut heirs, mut regencies) = (0, 0, 0);
    for entry in save.countries.iter() {
        if let Some(government) = entry.data().map(|x| &x.government)
            && let Some(regency) = government.regency
        {
            regencies += 1;
            assert!(government.regent.is_some());
            assert!(government.regency_start_date.unwrap() <= save.metadata.date);
            let away = regency.to_str() == "expedition_regency";
            assert_eq!(government.ruler.is_some(), away);
        }
        let heir = entry.data().and_then(|x| x.government.heir);
        if let Some(heir) = heir.filter(|_| landed.contains(&entry.id())) {
            heirs += 1;
            assert!(save.character_db.database.get(heir).is_some());
        }
        let Some(ruler) = entry.data().and_then(|x| x.government.ruler) else {
            assert_eq!(save.ruler_term_manager.open_term(entry.id()), None);
            continue;
        };
        rulers += 1;
        let terms = save.ruler_term_manager.terms(entry.id());
        assert_eq!(terms.iter().filter(|x| x.end_date.is_none()).count(), 1);
        let term = save.ruler_term_manager.open_term(entry.id()).unwrap();
        assert_eq!(term.ruler, Some(ruler));
        assert!(term.start_date.is_some());
        assert!(save.character_db.database.get(ruler).is_some());
    }
    assert!(rulers > 0);
    assert!(heirs > 0);
    assert!(regencies > 0);

    let mut led = 0;
    for union in save.international_organization_manager.unions() {
        if let Some(leader) = union.leader() {
            led += 1;
            assert!(union.members.iter().any(|(member, _)| *member == leader));
        }
    }
    assert!(led > 0);
}

/// Late in a campaign there is a hegemon of every kind, each a great power.
fn assert_hegemons(save: &Gamestate<'_>) {
    let great_powers = &save.great_power_manager;
    let hegemons = great_powers.hegemons;
    for hegemon in [
        hegemons.economic,
        hegemons.naval,
        hegemons.military,
        hegemons.diplomatic,
        hegemons.cultural,
    ] {
        let hegemon = hegemon.expect("a hegemon");
        let country = hegemon.country;
        assert!(great_powers.members.iter().any(|x| x.country == country));
        let dated = save.metadata.version.minor > 0;
        assert_eq!(hegemon.start_date.is_some(), dated);
    }
}

/// The game made some of the countries during play, but not most.
fn assert_dynamic_countries(save: &Gamestate<'_>) {
    let countries = save.countries.iter().filter_map(|entry| entry.data());
    let (dynamic, others): (Vec<_>, Vec<_>) = countries.partition(|x| x.dynamic);
    assert!(!dynamic.is_empty());
    assert!(dynamic.len() < others.len());
}

/// Every kind of relation is there, and the subjects that are being annexed
/// are subjects.
fn assert_diplomacy(save: &Gamestate<'_>) {
    let diplomacy = &save.diplomacy_manager;
    let is = |kind| move |x: &DiplomaticRelation| x.kind == kind;
    let alliance = is(DiplomaticRelationKind::Alliance);
    let guarantee = is(DiplomaticRelationKind::Guarantee);
    assert!(diplomacy.mutual_relations().any(alliance));
    assert!(!diplomacy.mutual_relations().any(guarantee));
    assert!(diplomacy.one_way_relations().any(guarantee));
    assert!(!diplomacy.one_way_relations().any(alliance));
    assert!(diplomacy.entries().any(|x| !x.rivals.is_empty()));

    assert!(diplomacy.royal_marriages().len() > 0);
    for marriage in diplomacy.royal_marriages() {
        assert_ne!(marriage.first, marriage.second);
    }

    let subjects: HashSet<_> = diplomacy
        .dependencies()
        .map(|x| (x.first, x.second))
        .collect();
    assert!(diplomacy.annexations().len() > 0);
    for annexation in diplomacy.annexations() {
        assert!(subjects.contains(&(annexation.overlord, annexation.subject)));
    }
}

/// The country of a trade is in one of two places, never in both. What the
/// trades bring to a market is what the market got by trade, good by good, but
/// for the few trades that changed since.
fn assert_trades(save: &Gamestate<'_>) {
    let paths = &save.trade_path_manager.database;
    let mut moved: HashMap<_, f64> = HashMap::new();
    for trade in save.trade_manager.database.iter() {
        let path = paths.get(trade.path.expect("a path")).unwrap();
        let trader = trade.owner.xor(path.country).expect("one country");
        assert_eq!(paths.trader(trade), Some(trader));
        assert!(save.countries.get(trader).is_some());
        assert!(save.market_manager.get(path.from).is_some());
        *moved.entry((path.to, trade.which)).or_default() += trade.effect;
    }
    let (mut same, mut all) = (0, 0);
    for (id, market) in save.market_manager.database.iter_with_id() {
        for good in market.goods {
            let supplied = good.supplied.iter().find(|x| x.0.to_str() == "Trade");
            if let Some((_, amount)) = supplied {
                let moved = moved.get(&(id, good.good)).copied().unwrap_or_default();
                all += 1;
                same += usize::from((moved - amount).abs() < 1e-3);
            }
        }
    }
    assert!(all > 1000);
    assert!(same * 100 >= all * 98, "{same} of {all}");
}

/// Since 1.2, the losses of a side are those of its participants, and the
/// ships among them are those that the battles of the war sank. The name of a
/// civil war tells the country that it is in.
fn assert_wars(save: &Gamestate<'_>) {
    let mut ships = 0.0;
    let mut civil_wars = 0;
    for (id, war) in save.war_manager.database.iter_with_id() {
        let name = war.name.as_ref().expect("a name");
        if name.template.to_str() == "CIVIL_WAR_NAME" {
            civil_wars += 1;
            let Some(CountryName::Object(rebels)) = &name.first else {
                panic!("{id:?} has no rebels")
            };
            assert!(rebels.bases.base.is_some(), "{id:?}");
            assert!(rebels.override_adj.is_some(), "{id:?}");
        }
        for (side, losses) in [
            (WarSide::Attacker, war.attacker_losses),
            (WarSide::Defender, war.defender_losses),
        ] {
            let mut expected = HashMap::new();
            for loss in war
                .participants
                .iter()
                .filter(|x| x.side() == Some(side))
                .flat_map(|x| x.history)
                .filter_map(|x| x.joined.as_ref()?.losses)
                .flatten()
            {
                *expected.entry((loss.unit, loss.cause)).or_insert(0) += loss.amount;
            }
            let losses = losses.expect("losses of the side");
            let actual: HashMap<_, _> = losses
                .iter()
                .map(|x| ((x.unit, x.cause), x.amount))
                .collect();
            assert_eq!(actual, expected, "{id:?} {side:?}");

            let sunk: i32 = losses
                .iter()
                .filter(|x| x.unit.is_ship() && x.cause == WarLossCause::Battle)
                .map(|x| x.amount)
                .sum();
            let in_battles: f64 = war
                .battles
                .iter()
                .map(|battle| {
                    let units = if battle.attacker_side() == Some(side) {
                        &battle.attacker
                    } else {
                        &battle.defender
                    };
                    units.losses.ships().unwrap()
                })
                .sum();
            assert_eq!(f64::from(sunk), in_battles, "{id:?} {side:?}");
            ships += in_battles;
        }
    }
    assert!(ships > 0.0);
    assert!(civil_wars > 0);
}

/// Since 1.2, the parts of a figure add up to it.
fn assert_ledgers(save: &Gamestate<'_>) {
    let assert_sum = |parts: f64, total: f64, what: &str| {
        assert!((parts - total).abs() < 1e-9, "{what}: {parts} != {total}");
    };

    let mut paid: HashMap<CountryId, f64> = HashMap::new();
    for estate in save.estate_manager.database {
        *paid.entry(estate.country).or_default() += estate.paid_taxes.unwrap_or_default();
    }
    let mut owners = HashSet::new();
    let (mut cores, mut integrating) = (0, 0);
    for entry in save.locations.iter() {
        let location = entry.location();
        if location.owner.is_dummy() {
            continue;
        }
        owners.insert(location.owner);
        let sum = |parts: &[(_, f64)]| parts.iter().map(|(_, x)| x).sum::<f64>();
        assert_sum(sum(location.estate_tax), location.tax, "tax base");
        let wealth = location.estate_possible_tax.unwrap_or_default();
        assert_sum(sum(wealth), location.possible_tax, "wealth");

        assert!(location.previous_owner.is_some());
        assert!(location.last_owner_change.unwrap() <= save.metadata.date);
        integrating += location
            .integration
            .iter()
            .filter(|x| x.state == IntegrationState::Conquered && x.progress.is_some())
            .count();
        let mut by_owner = location
            .integration
            .iter()
            .filter(|x| x.country == location.owner);
        let state = by_owner.next().expect("a state for the owner").state;
        assert_eq!(by_owner.next(), None);
        if state == IntegrationState::Core {
            cores += 1;
            assert!(location.cores.contains(&location.owner));
        }

        if let Some(stats) = &location.population.pop_stats {
            let births = stats
                .changes
                .iter()
                .filter(|x| x.cause == PopulationChangeCause::Reproduction)
                .map(|x| x.change)
                .sum();
            let expected = location.population.changes.reproduction.total();
            assert_sum(births, expected, "births");
        }
    }
    assert!(cores > 0);
    assert!(integrating > 0);
    for id in owners {
        let country = save.countries.get_entry(id).unwrap();
        let income = country.data().unwrap().last_months_tax_income;
        assert_sum(paid[&id], income, "tax income");
    }
}

fn assert_ironman_1_2(save: &Gamestate<'_>) {
    assert_dynamic_countries(save);
    assert_diplomacy(save);
    assert_rulers(save);
    assert_trades(save);
    assert_wars(save);
    assert_ledgers(save);
}

/// Since 1.4, countries record their expenses by kind. Buildings add up to
/// their kind, but for the prices, which are those of another day.
fn assert_milan_1_4_expenses(save: &Gamestate<'_>) {
    let mut upkeep: HashMap<CountryId, f64> = HashMap::new();
    for building in save.building_manager.database.iter() {
        assert!(building.upkeep.is_none() || building.last_months_profit.is_none());
        *upkeep.entry(building.owner).or_default() += building.upkeep.unwrap_or_default();
    }
    let recorded: Vec<_> = save
        .countries
        .iter()
        .filter_map(|entry| {
            let kinds = entry.data()?.last_month_maintenance?;
            assert!(kinds.iter().all(|(x, _)| *x != MaintenanceKind::Other));
            let (_, cost) = kinds.iter().find(|x| x.0 == MaintenanceKind::Buildings)?;
            (*cost > 100.0).then_some((entry.id(), *cost))
        })
        .collect();
    assert!(recorded.len() > 10);
    let close = recorded
        .iter()
        .filter(|(id, cost)| {
            let upkeep = upkeep.get(id).copied().unwrap_or_default();
            (upkeep / cost - 1.0).abs() < 0.05
        })
        .count();
    assert!(close * 10 >= recorded.len() * 9, "{close} are close");
}

fn assert_milan_1_4(save: &Gamestate<'_>) {
    assert_hegemons(save);
    assert_dynamic_countries(save);
    assert_diplomacy(save);
    assert_rulers(save);
    assert_trades(save);
    assert_wars(save);
    assert_ledgers(save);
    assert_milan_1_4_expenses(save);
    assert_milan_1_4_buildings(save);
    assert_ledger_tax_and_trade_income(save);
    assert_milan_1_4_production(save);
}

/// Saves before 1.3 record the game's estimate, which takes precedence.
fn assert_estimated_tax_and_trade_income(save: &Gamestate<'_>) {
    let mut estimates = save
        .countries
        .iter()
        .filter_map(|entry| entry.data())
        .filter_map(|country| {
            let estimate = country.estimated_monthly_income_trade_and_tax?;
            Some((country, estimate))
        })
        .peekable();
    assert!(estimates.peek().is_some());
    for (country, estimate) in estimates {
        assert_eq!(country.monthly_tax_and_trade_income(), estimate);
    }
}

fn assert_clandeboye_1_0(save: &Gamestate<'_>) {
    assert_hegemons(save);
    assert_dynamic_countries(save);
    assert_diplomacy(save);
    assert_estimated_tax_and_trade_income(save);
    assert_rulers(save);
    assert_trades(save);
}

#[rstest]
#[case("ironman-1.0.eu5", None)]
#[case(
    "debug-1.0.eu5",
    Some(assert_production_records as GamestateAssertions)
)]
#[case(
    "Clandeboye.eu5",
    Some(assert_clandeboye_1_0 as GamestateAssertions)
)]
#[case("mp_cas_1374_03_06.eu5", None)]
#[case(
    "SP_ironman_95ff2d32-01d9-446a-98bb-9eec434606a5.eu5",
    Some(assert_ironman_1_2 as GamestateAssertions)
)]
#[case("SP_ironman_aa80180a-6b96-4666-a3f2-5d4587b0751e.eu5", None)]
#[case(
    "SP_MLO_1617_04_01_166d38a1-bffb-4182-9e37-9540b0c2ac4f.eu5",
    Some(assert_milan_1_4 as GamestateAssertions)
)]
fn deserialization_regression_test(
    #[case] filename: &str,
    #[case] assertions: Option<GamestateAssertions>,
) {
    let file = utils::request_file(filename);
    let save = Eu5File::from_file(file).unwrap();
    can_deserialize_meta(&save);
    can_deserialize_gamestate(&save, assertions);
}

/// Mod names are keys that the game quotes, and from SAV02 the binary format
/// keeps them as the only keys stored as quoted strings.
#[test]
fn test_melt_quotes_mod_names() {
    let resolver = &*TOKENS;
    if resolver.is_empty() {
        return;
    }

    let file = utils::request_file("SP_ironman_aa80180a-6b96-4666-a3f2-5d4587b0751e.eu5");
    let save = Eu5File::from_file(file).unwrap();
    let mut melted = Vec::new();
    save.meta()
        .unwrap()
        .melt(MeltOptions::default(), resolver, &mut melted)
        .unwrap();
    let melted = Eu5File::from_slice(melted.as_slice()).unwrap();

    #[derive(Debug, Deserialize)]
    struct Meta {
        metadata: Metadata,
    }

    #[derive(Debug, Deserialize)]
    struct Metadata {
        playthrough_playset_info: PlaysetInfo,
    }

    #[derive(Debug, Deserialize)]
    struct PlaysetInfo {
        history_mods_used: Vec<HashMap<String, String>>,
    }

    let eu5save::SaveMetadataKind::Text(mut meta) = melted.meta().unwrap() else {
        panic!("melted metadata should be text");
    };
    let meta: Meta = meta.deserializer().deserialize().unwrap();
    let mods = meta
        .metadata
        .playthrough_playset_info
        .history_mods_used
        .into_iter()
        .flat_map(|x| x.into_keys())
        .collect::<HashSet<_>>();
    assert!(mods.contains("AI Mercenary Restrictions"), "{mods:?}");
    assert!(mods.contains("(1.2) Dense Tech Tree"), "{mods:?}");

    let eu5save::SaveMetadataKind::Text(mut meta) = melted.meta().unwrap() else {
        panic!("melted metadata should be text");
    };
    let mut text = Vec::new();
    meta.read_to_end(&mut text).unwrap();
    let text = String::from_utf8(text).unwrap();
    let lines = text.lines().map(str::trim_start).collect::<Vec<_>>();
    for name in &mods {
        let quoted = format!("\"{name}\"=");
        let unquoted = format!("{name}=");
        assert!(lines.iter().any(|line| line.starts_with(&quoted)), "{name}");
        assert!(
            !lines.iter().any(|line| line.starts_with(&unquoted)),
            "{name}"
        );
    }
}
