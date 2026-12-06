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
/// header when present. The header hashes the stored bytes, so files stored
/// content-encoded (gzip) are not verified. Transport errors, server errors
/// and mismatches are retried with exponential backoff.
#[cfg(not(any(miri, target_family = "wasm")))]
pub fn download(url: &str) -> Vec<u8> {
    const ATTEMPTS: u32 = 5;
    for attempt in 0..ATTEMPTS {
        if attempt > 0 {
            std::thread::sleep(std::time::Duration::from_secs(1 << (attempt - 1)));
        }
        // Compression must stay on: without `Accept-Encoding`, the CDN decodes
        // gzip-stored files and drops `content-encoding` but keeps the sha1 of
        // the stored bytes, so every such file would fail verification.
        let resp = match attohttpc::get(url).allow_compression(true).send() {
            Ok(resp) if resp.is_success() => resp,
            Ok(resp) if is_transient(resp.status()) => {
                eprintln!("failed to download {url}: HTTP {}", resp.status());
                continue;
            }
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
            .and_then(|x| x.to_str().ok())
            .and_then(parse_b2_sha1);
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
    panic!("failed to download {url} after {ATTEMPTS} attempts");
}

#[cfg(not(any(miri, target_family = "wasm")))]
fn is_transient(status: attohttpc::StatusCode) -> bool {
    use attohttpc::StatusCode;
    status.is_server_error()
        || status == StatusCode::REQUEST_TIMEOUT
        || status == StatusCode::TOO_MANY_REQUESTS
}

/// B2 sends `none` for large files uploaded in parts, and prefixes a sha1
/// supplied after the body with `unverified:`. Only a bare hex digest is
/// comparable.
#[cfg(not(any(miri, target_family = "wasm")))]
fn parse_b2_sha1(header: &str) -> Option<String> {
    let hex = header.strip_prefix("unverified:").unwrap_or(header);
    (hex.len() == 40 && hex.bytes().all(|b| b.is_ascii_hexdigit()))
        .then(|| hex.to_ascii_lowercase())
}

/// Wasm and miri have no network access, so a native run must fill the cache first.
#[cfg(any(miri, target_family = "wasm"))]
pub fn download(url: &str) -> Vec<u8> {
    panic!("{url} is not cached and cannot be downloaded here, run natively first");
}

/// Download a file to `path`. The data is written to a temporary file next
/// to `path` and renamed into place, so an interrupted run never leaves a
/// partial file at `path` for a later run to mistake for a cached one.
pub fn download_to(url: &str, path: &Path) {
    let data = download(url);
    let dir = path.parent().expect("download path to have a parent");
    std::fs::create_dir_all(dir)
        .unwrap_or_else(|e| panic!("failed to create {}: {e}", dir.display()));
    // Unique per process and per call, so concurrent writers never share one.
    static COUNTER: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);
    let n = COUNTER.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
    let mut tmp = path.as_os_str().to_owned();
    tmp.push(format!(".{}.{n}.tmp", std::process::id()));
    let tmp = PathBuf::from(tmp);
    if let Err(e) = std::fs::write(&tmp, data).and_then(|()| std::fs::rename(&tmp, path)) {
        let _ = std::fs::remove_file(&tmp);
        panic!("failed to write {}: {e}", path.display());
    }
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
            download_to(&url, &cache);
        }
    } else {
        println!("cache hit: {name}");
    }

    File::open(cache).unwrap()
}

#[cfg(all(test, not(any(miri, target_family = "wasm"))))]
mod tests {
    use super::parse_b2_sha1;

    #[test]
    fn b2_sha1_header() {
        let hex = "a9993e364706816aba3e25717850c26c9cd0d89d";
        assert_eq!(parse_b2_sha1(hex).as_deref(), Some(hex));
        let unverified = format!("unverified:{hex}");
        assert_eq!(parse_b2_sha1(&unverified).as_deref(), Some(hex));
        let upper = hex.to_ascii_uppercase();
        assert_eq!(parse_b2_sha1(&upper).as_deref(), Some(hex));
        assert_eq!(parse_b2_sha1("none"), None);
        assert_eq!(parse_b2_sha1(""), None);
        assert_eq!(parse_b2_sha1(&hex[1..]), None);
    }
}
