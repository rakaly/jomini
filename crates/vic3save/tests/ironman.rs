use highway::HighwayHash;
use jomini::binary::TokenResolver;
use std::{
    error::Error,
    io::{BufWriter, Read},
    sync::LazyLock,
};
use vic3save::{
    BasicTokenResolver, DeserializeVic3, JominiFileKind, MeltOptions, Vic3Date, Vic3File, Vic3Melt,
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
