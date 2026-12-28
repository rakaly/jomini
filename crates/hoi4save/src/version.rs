use std::str::FromStr;

/// The first two numbers of the game version, which name a release
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub(crate) struct GameVersion {
    major: u16,
    minor: u16,
}

impl GameVersion {
    pub(crate) const fn new(major: u16, minor: u16) -> Self {
        GameVersion { major, minor }
    }
}

/// Reads the text that a save has, `Case Green v1.18.1.0.8549 (de98)`, which is
/// the only form of the version there
impl FromStr for GameVersion {
    type Err = ();

    fn from_str(text: &str) -> Result<Self, Self::Err> {
        let release = |word: &str| {
            let mut numbers = word.strip_prefix('v')?.split('.');
            let major = numbers.next()?.parse().ok()?;
            let minor = numbers.next()?.parse().ok()?;
            Some(GameVersion { major, minor })
        };
        text.split(' ').find_map(release).ok_or(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn reads_the_version_after_the_name_of_the_release() {
        let version = |text: &str| text.parse::<GameVersion>().ok();
        assert_eq!(
            version("Collie v1.10.3 (aa89)"),
            Some(GameVersion::new(1, 10))
        );
        assert_eq!(
            version("Victory v2 v1.21.0.0.ab12 (de98)"),
            Some(GameVersion::new(1, 21))
        );
        assert_eq!(version("Case Green 1.18"), None);
        assert_eq!(version(""), None);
        assert!(GameVersion::new(1, 9) < GameVersion::new(1, 17));
    }
}
