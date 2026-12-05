//! Test support shared by the game crates: token files and save fixtures.
//!
//! Token files are private. They are read from `PDX_TOKENS_DIR`, or from
//! `assets/tokens` at the workspace root, with the layout of the tokens
//! repository (`eu4.txt`, `ck3.txt`, ...). A missing file is not an error,
//! so that tests can skip when no tokens are installed.
//!
//! Save fixtures are fetched from a CDN on first use and cached under
//! `assets/saves/<game>`. Each game crate lists the fixtures its tests use
//! in `tests/fixtures.txt`. CI keys the fixture cache on that file and, with
//! `PDX_FIXTURES_LOG` set, records every access to check the list. To
//! regenerate a list, run the tests with the variable set and `sort -u` the
//! file.

use std::fs::File;
use std::io::{Read, Write};
use std::path::{Path, PathBuf};
use std::sync::{Mutex, PoisonError};

fn assets_dir() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("..")
        .join("..")
        .join("assets")
}

/// Read the token file for a game.
///
/// Returns an empty buffer when no token file is installed.
pub fn tokens(game: &str) -> Vec<u8> {
    let dir = std::env::var_os("PDX_TOKENS_DIR")
        .map(PathBuf::from)
        .unwrap_or_else(|| assets_dir().join("tokens"));
    std::fs::read(dir.join(format!("{game}.txt"))).unwrap_or_default()
}

/// Read a save fixture into memory, fetching it into the cache on first use.
pub fn read(game: &str, name: &str) -> Vec<u8> {
    let mut data = Vec::new();
    request_file(game, name).read_to_end(&mut data).unwrap();
    data
}

/// Tests run in parallel, so each line is one append.
fn log_access(name: &str) {
    let Some(path) = std::env::var_os("PDX_FIXTURES_LOG") else {
        return;
    };
    let mut log = std::fs::OpenOptions::new()
        .create(true)
        .append(true)
        .open(path)
        .expect("PDX_FIXTURES_LOG to be writable");
    log.write_all(format!("{name}\n").as_bytes()).unwrap();
}

/// Download a file into memory, verifying it against the `x-bz-content-sha1`
/// header when present. The header hashes the stored bytes, so it does not
/// apply to a content-encoded body. Transport errors and mismatches are retried.
#[cfg(not(any(miri, target_family = "wasm")))]
pub fn download(url: &str) -> Vec<u8> {
    for _ in 0..5 {
        let resp = match attohttpc::get(url).send() {
            Ok(resp) if resp.is_success() => resp,
            Ok(resp) => panic!("expected HTTP 200 from {url}, got {}", resp.status()),
            Err(e) => {
                eprintln!("failed to download {url}: {e}");
                continue;
            }
        };
        let headers = resp.headers();
        let expected = headers
            .get("x-bz-content-sha1")
            .filter(|_| !headers.contains_key("content-encoding"))
            .cloned();
        let data = match resp.bytes() {
            Ok(data) => data,
            Err(e) => {
                eprintln!("failed to download {url}: {e}");
                continue;
            }
        };
        if expected.is_none_or(|x| x == sha1_smol::Sha1::from(&data).digest().to_string()) {
            return data;
        }
        eprintln!("sha1 mismatch for {url}");
    }
    panic!("failed to download {url} after 5 attempts");
}

/// Wasm and miri have no network access, so a native run must fill the cache first.
#[cfg(any(miri, target_family = "wasm"))]
pub fn download(url: &str) -> Vec<u8> {
    panic!("{url} is not cached and cannot be downloaded here, run natively first");
}

static FETCH: Mutex<()> = Mutex::new(());

/// Open a save fixture, fetching it into the cache on first use.
pub fn request_file(game: &str, name: &str) -> File {
    log_access(name);
    let cache = assets_dir().join("saves").join(game).join(name);
    if !cache.exists() {
        let _guard = FETCH.lock().unwrap_or_else(PoisonError::into_inner);
        if !cache.exists() {
            println!("cache miss: {name}");
            let url = format!("https://cdn-dev.pdx.tools/{game}-saves/{name}");
            let data = download(&url);
            let dir = cache.parent().unwrap();
            std::fs::create_dir_all(dir).unwrap();
            let tmp = dir.join(format!("{name}.{}.tmp", std::process::id()));
            std::fs::write(&tmp, data).unwrap();
            std::fs::rename(&tmp, &cache).unwrap();
        }
    } else {
        println!("cache hit: {name}");
    }

    File::open(cache).unwrap()
}
