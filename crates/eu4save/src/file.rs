//! Parsing and deserializing EU4 save files
use crate::{
    flavor::Eu4Flavor,
    melt,
    models::{Eu4Save, GameState, Meta},
    Encoding, Eu4Error, Eu4ErrorKind, MeltOptions, MeltedDocument,
};
use jomini::{
    binary::TokenResolver,
    text::de::{SliceSource, TextDeserializer},
};
use rawzip::{CompressionMethod, FileReader, ReaderAt};
use serde::de::DeserializeOwned;
use std::{
    collections::HashSet,
    fmt::Display,
    fs::File,
    io::{Cursor, Read, Seek, Write},
};

#[cfg(feature = "zstd_c")]
use std::io::BufReader;

const TXT_HEADER: &[u8] = b"EU4txt";
const BIN_HEADER: &[u8] = b"EU4bin";

pub struct Eu4File {}

impl Eu4File {
    pub fn from_slice(data: &[u8]) -> Result<Eu4SliceFile<'_>, Eu4Error> {
        match file_header(data) {
            Some((FileHeader::Text, data)) => Ok(Eu4SliceFile {
                kind: Eu4SliceFileKind::Text(Eu4Text(data)),
            }),
            Some((FileHeader::Binary, data)) => Ok(Eu4SliceFile {
                kind: Eu4SliceFileKind::Binary(Eu4Binary(data)),
            }),
            None => {
                let archive = rawzip::ZipArchive::from_slice(data).map_err(Eu4ErrorKind::Zip)?;
                let archive = archive.into_cursor_archive();

                let mut buf = vec![0u8; rawzip::RECOMMENDED_BUFFER_SIZE];
                let archive = Eu4Zip::try_from_archive(archive, &mut buf)?;
                Ok(Eu4SliceFile {
                    kind: Eu4SliceFileKind::Zip(Box::new(archive)),
                })
            }
        }
    }

    pub fn from_file(mut file: File) -> Result<Eu4FsFile<FileReader>, Eu4Error> {
        let mut header = [0u8; TXT_HEADER.len()];
        file.read_exact(&mut header)?;
        match file_header(&header) {
            Some((FileHeader::Text, _)) => Ok(Eu4FsFile {
                kind: Eu4FsFileKind::Text(file),
            }),
            Some((FileHeader::Binary, _)) => Ok(Eu4FsFile {
                kind: Eu4FsFileKind::Binary(Eu4Binary(file)),
            }),
            None => {
                let mut buf = vec![0u8; rawzip::RECOMMENDED_BUFFER_SIZE];
                let archive =
                    rawzip::ZipArchive::from_file(file, &mut buf).map_err(Eu4ErrorKind::Zip)?;
                let archive = Eu4Zip::try_from_archive(archive, &mut buf)?;
                Ok(Eu4FsFile {
                    kind: Eu4FsFileKind::Zip(Box::new(archive)),
                })
            }
        }
    }
}

pub struct Eu4Text<'a>(&'a [u8]);

impl<'a> Eu4Text<'a> {
    pub fn get_ref(&self) -> &[u8] {
        self.0
    }

    /// Returns a text-only deserializer for the save.
    ///
    /// Callers that also deserialize with an [`Eu4Modeller`] can keep one
    /// copy of the text model by using the modeller with [`Encoding::Text`].
    pub fn deserializer(&self) -> TextDeserializer<SliceSource<'a>, Eu4Flavor> {
        TextDeserializer::from_slice(self.0, Eu4Flavor::new())
    }
}

pub struct Eu4Binary<R>(R);
impl<R> Eu4Binary<R>
where
    R: Read,
{
    pub fn get_ref(&self) -> &R {
        &self.0
    }

    pub fn as_ref(&self) -> Eu4Binary<&R> {
        Eu4Binary(&self.0)
    }

    pub fn deserializer<'a, Resolver>(self, resolver: Resolver) -> Eu4Modeller<'a, Resolver>
    where
        R: Read + 'a,
        Resolver: TokenResolver,
    {
        Eu4Modeller::from_reader(self.0, resolver).with_encoding(Encoding::Binary)
    }

    pub fn melt<Resolver, Writer>(
        self,
        options: MeltOptions,
        resolver: Resolver,
        mut output: Writer,
    ) -> Result<MeltedDocument, Eu4Error>
    where
        Resolver: TokenResolver,
        Writer: Write,
    {
        output.write_all(b"EU4txt\n")?;
        melt::melt(self.0, output, resolver, options.check_header(false))
    }
}

impl<R> Clone for Eu4Binary<R>
where
    R: Clone,
{
    fn clone(&self) -> Self {
        Self(self.0.clone())
    }
}

impl<R> Copy for Eu4Binary<R> where R: Copy {}

pub enum Eu4SliceFileKind<'a> {
    Text(Eu4Text<'a>),
    Binary(Eu4Binary<&'a [u8]>),
    Zip(Box<Eu4Zip<Cursor<&'a [u8]>>>),
}

pub struct Eu4SliceFile<'a> {
    kind: Eu4SliceFileKind<'a>,
}

impl<'a> Eu4SliceFile<'a> {
    pub fn kind(&self) -> &Eu4SliceFileKind<'_> {
        &self.kind
    }

    pub fn kind_mut(&'a mut self) -> &'a mut Eu4SliceFileKind<'a> {
        &mut self.kind
    }

    pub fn encoding(&self) -> Encoding {
        match &self.kind {
            Eu4SliceFileKind::Text(_) => Encoding::Text,
            Eu4SliceFileKind::Binary(_) => Encoding::Binary,
            Eu4SliceFileKind::Zip(archive) => {
                if archive.is_text {
                    Encoding::TextZip
                } else {
                    Encoding::BinaryZip
                }
            }
        }
    }

    pub fn parse_save<Resolver>(&self, resolver: Resolver) -> Result<Eu4Save, Eu4Error>
    where
        Resolver: TokenResolver,
    {
        match &self.kind {
            Eu4SliceFileKind::Text(data) => Ok(data.deserializer().deserialize()?),
            Eu4SliceFileKind::Binary(data) => data.deserializer(resolver).deserialize(),
            Eu4SliceFileKind::Zip(archive) => {
                let meta: Meta = archive.deserialize_entry(archive.meta, &resolver)?;
                let game: GameState = archive.deserialize_entry(archive.gamestate, &resolver)?;
                Ok(Eu4Save { meta, game })
            }
        }
    }

    pub fn size(&self) -> usize {
        match &self.kind {
            Eu4SliceFileKind::Text(data) => data.0.len(),
            Eu4SliceFileKind::Binary(data) => data.0.len(),
            Eu4SliceFileKind::Zip(archive) => {
                (archive.meta.uncompressed_size_hint()
                    + archive.gamestate.uncompressed_size_hint()
                    + archive.ai.uncompressed_size_hint()) as usize
            }
        }
    }

    pub fn melt<Resolver, Writer>(
        &self,
        options: MeltOptions,
        resolver: Resolver,
        mut output: Writer,
    ) -> Result<MeltedDocument, Eu4Error>
    where
        Resolver: TokenResolver,
        Writer: Write,
    {
        match &self.kind {
            Eu4SliceFileKind::Text(data) => {
                output.write_all(b"EU4txt\n")?;
                output.write_all(data.0)?;
                Ok(MeltedDocument::new())
            }
            Eu4SliceFileKind::Binary(data) => data.melt(options, resolver, output),
            Eu4SliceFileKind::Zip(zip) => zip.melt(options, resolver, output),
        }
    }
}

pub struct Eu4ZipEntry<R: Read> {
    reader: ZipEntryVerifier<CompressedFileReader<R>>,
}

struct ZipEntryVerifier<R> {
    reader: R,
    crc: platform_crc::Crc,
    expected: rawzip::ZipVerification,
    size: u64,
}

impl<R: Read> ZipEntryVerifier<R> {
    fn new(reader: R, expected: rawzip::ZipVerification) -> Self {
        Self {
            reader,
            crc: platform_crc::Crc::new(),
            expected,
            size: 0,
        }
    }
}

impl<R: Read> Read for ZipEntryVerifier<R> {
    fn read(&mut self, buf: &mut [u8]) -> std::io::Result<usize> {
        if buf.is_empty() {
            return Ok(0);
        }

        let read = self.reader.read(buf)?;
        self.crc.update(&buf[..read]);
        self.size += read as u64;

        if read == 0 || self.size >= self.expected.uncompressed_size {
            verify_zip_entry(
                self.expected,
                rawzip::ZipVerification {
                    crc: self.crc.checksum(),
                    uncompressed_size: self.size,
                },
            )?;
        }

        Ok(read)
    }
}

fn verify_zip_entry(
    expected: rawzip::ZipVerification,
    actual: rawzip::ZipVerification,
) -> std::io::Result<()> {
    expected
        .valid(actual)
        .map_err(|err| std::io::Error::new(std::io::ErrorKind::InvalidData, err))
}

#[cfg(target_family = "wasm")]
mod platform_crc {
    pub(super) struct Crc(rawzip::Crc32);

    impl Crc {
        pub(super) fn new() -> Self {
            Self(rawzip::Crc32::new())
        }

        pub(super) fn update(&mut self, data: &[u8]) {
            self.0.update(data);
        }

        pub(super) fn checksum(&self) -> u32 {
            self.0.checksum()
        }
    }
}

#[cfg(not(target_family = "wasm"))]
mod platform_crc {
    pub(super) struct Crc(flate2::Crc);

    impl Crc {
        pub(super) fn new() -> Self {
            Self(flate2::Crc::new())
        }

        pub(super) fn update(&mut self, data: &[u8]) {
            self.0.update(data);
        }

        pub(super) fn checksum(&self) -> u32 {
            self.0.sum()
        }
    }
}

impl<R> Eu4ZipEntry<R>
where
    R: Read,
{
    pub fn deserialize<T, Resolver>(&mut self, resolver: Resolver) -> Result<T, Eu4Error>
    where
        T: DeserializeOwned,
        Resolver: TokenResolver,
    {
        let mut modeller = Eu4Modeller::from_reader(&mut self.reader, resolver);
        let data: T = modeller.deserialize()?;
        Ok(data)
    }

    /// Melts a binary entry. Returns an error for a text entry; use
    /// [`Eu4Zip::meta`] to melt the metadata of either encoding.
    pub fn melt<Resolver, Writer>(
        &mut self,
        options: MeltOptions,
        resolver: Resolver,
        mut output: Writer,
    ) -> Result<MeltedDocument, Eu4Error>
    where
        Resolver: TokenResolver,
        Writer: Write,
    {
        output.write_all(b"EU4txt\n")?;
        melt(
            &mut self.reader,
            output,
            resolver,
            options.skip_checksum(false),
        )
    }
}

impl<R> Read for Eu4ZipEntry<R>
where
    R: Read,
{
    fn read(&mut self, buf: &mut [u8]) -> std::io::Result<usize> {
        self.reader.read(buf)
    }
}

/// The `meta` entry of a compressed save, which knows its encoding.
///
/// Returned by [`Eu4Zip::meta`]. Melting it writes only the metadata, as a
/// standalone text document that ends with the metadata's checksum, like the
/// `meta` entry of a text save.
///
/// The entry is read once, so [`melt`](Self::melt) and
/// [`deserialize`](Self::deserialize) consume it. Call [`Eu4Zip::meta`] again
/// to read the metadata again.
pub struct Eu4ZipMeta<R: Read> {
    entry: Eu4ZipEntry<R>,
    is_text: bool,
}

impl<R> Eu4ZipMeta<R>
where
    R: Read,
{
    /// Returns [`Encoding::TextZip`] or [`Encoding::BinaryZip`], the same as
    /// [`Eu4Zip::encoding`]
    pub fn encoding(&self) -> Encoding {
        if self.is_text {
            Encoding::TextZip
        } else {
            Encoding::BinaryZip
        }
    }

    /// Deserializes the metadata, such as into [`Meta`]
    pub fn deserialize<T, Resolver>(mut self, resolver: Resolver) -> Result<T, Eu4Error>
    where
        T: DeserializeOwned,
        Resolver: TokenResolver,
    {
        self.entry.deserialize(resolver)
    }

    /// Writes the metadata as text: text metadata is copied as is, and binary
    /// metadata is melted like [`Eu4ZipEntry::melt`]. Either way, the output
    /// keeps the checksum.
    ///
    /// Text metadata ignores `options` and `resolver`, and its returned
    /// document has no unknown tokens.
    pub fn melt<Resolver, Writer>(
        mut self,
        options: MeltOptions,
        resolver: Resolver,
        mut output: Writer,
    ) -> Result<MeltedDocument, Eu4Error>
    where
        Resolver: TokenResolver,
        Writer: Write,
    {
        if self.is_text {
            std::io::copy(&mut self.entry, &mut output)?;
            Ok(MeltedDocument::new())
        } else {
            self.entry.melt(options, resolver, output)
        }
    }
}

/// Copies a text entry, leaving out the checksum on its last line.
fn copy_without_checksum(mut reader: impl Read, mut output: impl Write) -> std::io::Result<()> {
    // Holds back enough bytes for a line feed and the checksum line after it
    const TAIL_LEN: usize = 64;

    let mut buf = [0u8; 32 * 1024];
    let mut tail = Vec::with_capacity(buf.len() + TAIL_LEN);
    loop {
        let read = match reader.read(&mut buf) {
            Ok(0) => break,
            Ok(read) => read,
            Err(e) if e.kind() == std::io::ErrorKind::Interrupted => continue,
            Err(e) => return Err(e),
        };

        tail.extend_from_slice(&buf[..read]);
        let flush = tail.len().saturating_sub(TAIL_LEN);
        output.write_all(&tail[..flush])?;
        tail.drain(..flush);
    }

    let end = match tail.iter().rposition(|&x| x == b'\n') {
        Some(i) if tail[i + 1..].starts_with(b"checksum=") => i,
        _ => tail.len(),
    };
    output.write_all(&tail[..end])
}

#[derive(Debug, Clone)]
pub struct Eu4Zip<R> {
    archive: rawzip::ZipArchive<R>,
    compression: rawzip::CompressionMethod,
    meta: rawzip::ZipArchiveEntryWayfinder,
    gamestate: rawzip::ZipArchiveEntryWayfinder,
    ai: rawzip::ZipArchiveEntryWayfinder,
    is_text: bool,
}

impl<R> Eu4Zip<R>
where
    R: rawzip::ReaderAt,
{
    pub fn try_from_archive(
        archive: rawzip::ZipArchive<R>,
        buf: &mut [u8],
    ) -> Result<Self, Eu4Error> {
        let mut meta = None;
        let mut gamestate = None;
        let mut ai = None;
        let mut entries = archive.entries(buf);
        let mut is_text = true;
        let mut header = [0u8; TXT_HEADER.len()];

        while let Ok(Some(entry)) = entries.next_entry() {
            let compression = entry.compression_method();
            match entry.file_path().as_ref() {
                b"meta" => {
                    let wayfinder = entry.wayfinder();
                    meta = Some(wayfinder);

                    let ent = archive.get_entry(wayfinder).map_err(Eu4ErrorKind::Zip)?;
                    let mut reader =
                        CompressedFileReader::from_compressed(ent.reader(), compression)?;
                    reader.read_exact(&mut header)?;

                    let header_type = file_header(&header)
                        .ok_or_else(|| Eu4Error::new(Eu4ErrorKind::UnknownHeader))?;
                    is_text = matches!(header_type, (FileHeader::Text, _));
                }
                b"gamestate" => gamestate = Some(entry.wayfinder()),
                b"ai" => ai = Some(entry.wayfinder()),
                _ => {}
            }

            if let (Some(meta), Some(gamestate), Some(ai)) = (meta, gamestate, ai) {
                return Ok(Eu4Zip {
                    archive,
                    meta,
                    gamestate,
                    ai,
                    compression,
                    is_text,
                });
            }
        }

        if meta.is_none() {
            return Err(Eu4ErrorKind::MissingFile(Eu4FileEntryName::Meta).into());
        }

        if gamestate.is_none() {
            return Err(Eu4ErrorKind::MissingFile(Eu4FileEntryName::Gamestate).into());
        }

        Err(Eu4ErrorKind::MissingFile(Eu4FileEntryName::Ai).into())
    }

    pub fn get(
        &self,
        name: Eu4FileEntryName,
    ) -> Result<Eu4ZipEntry<rawzip::ZipReader<&R>>, Eu4Error> {
        let wayfinder = match name {
            Eu4FileEntryName::Meta => self.meta,
            Eu4FileEntryName::Gamestate => self.gamestate,
            Eu4FileEntryName::Ai => self.ai,
        };

        let entry = self
            .archive
            .get_entry(wayfinder)
            .map_err(Eu4ErrorKind::Zip)?;
        let compressed = entry.reader();
        let expected = compressed.claim_verifier();
        let reader = CompressedFileReader::from_compressed(compressed, self.compression)?;
        let reader = ZipEntryVerifier::new(reader, expected);

        Ok(Eu4ZipEntry { reader })
    }

    /// Returns the `meta` entry, which knows whether the save is text or
    /// binary.
    pub fn meta(&self) -> Result<Eu4ZipMeta<rawzip::ZipReader<&R>>, Eu4Error> {
        let entry = self.get(Eu4FileEntryName::Meta)?;
        Ok(Eu4ZipMeta {
            entry,
            is_text: self.is_text,
        })
    }

    pub fn encoding(&self) -> Encoding {
        if self.is_text {
            Encoding::TextZip
        } else {
            Encoding::BinaryZip
        }
    }

    pub fn deserialize_entry<T, Resolver>(
        &self,
        entry: rawzip::ZipArchiveEntryWayfinder,
        resolver: Resolver,
    ) -> Result<T, Eu4Error>
    where
        T: DeserializeOwned,
        Resolver: TokenResolver,
    {
        let zip_entry = self.archive.get_entry(entry).map_err(Eu4ErrorKind::Zip)?;
        let compressed = zip_entry.reader();
        let expected = compressed.claim_verifier();
        let reader = CompressedFileReader::from_compressed(compressed, self.compression)?;
        let reader = ZipEntryVerifier::new(reader, expected);
        let data: T = Eu4Modeller::from_reader(reader, resolver).deserialize()?;
        Ok(data)
    }

    pub fn melt<Resolver, Writer>(
        &self,
        options: MeltOptions,
        resolver: Resolver,
        mut output: Writer,
    ) -> Result<MeltedDocument, Eu4Error>
    where
        Resolver: TokenResolver,
        Writer: Write,
    {
        if self.is_text {
            // Each entry ends in its own checksum, but like a save that is not
            // compressed, and like a melted binary save, only the last entry
            // keeps it.
            let meta = self.get(Eu4FileEntryName::Meta)?;
            copy_without_checksum(meta, &mut output)?;

            let mut header = [0u8; TXT_HEADER.len() + 1];
            let mut gamestate = self.get(Eu4FileEntryName::Gamestate)?;
            gamestate.read_exact(&mut header)?;

            // Entries don't end in a line feed, so one separates an entry from
            // the key that starts the next.
            output.write_all(b"\n")?;
            copy_without_checksum(gamestate, &mut output)?;

            let mut ai = self.get(Eu4FileEntryName::Ai)?;
            ai.read_exact(&mut header)?;
            output.write_all(b"\n")?;
            std::io::copy(&mut ai, &mut output)?;

            Ok(MeltedDocument::new())
        } else {
            output.write_all(b"EU4txt\n")?;
            let meta = self.get(Eu4FileEntryName::Meta)?;
            let meta_result = melt(meta, &mut output, &resolver, options.skip_checksum(true))?;

            // A closing brace already separates the key that follows it.
            if meta_result.ends_in_scalar {
                output.write_all(b"\n")?;
            }
            let gamestate = self.get(Eu4FileEntryName::Gamestate)?;
            let gamestate_result = melt(
                gamestate,
                &mut output,
                &resolver,
                options.skip_checksum(true),
            )?;

            if gamestate_result.ends_in_scalar {
                output.write_all(b"\n")?;
            }
            let ai = self.get(Eu4FileEntryName::Ai)?;
            let ai_result = melt(ai, &mut output, &resolver, options.skip_checksum(false))?;

            let union = meta_result
                .unknown_tokens
                .iter()
                .chain(gamestate_result.unknown_tokens.iter())
                .chain(ai_result.unknown_tokens.iter())
                .copied()
                .collect::<HashSet<u16>>();

            Ok(MeltedDocument {
                unknown_tokens: union,
                ends_in_scalar: ai_result.ends_in_scalar,
            })
        }
    }
}

pub enum Eu4FsFileKind<R> {
    Text(File),
    Binary(Eu4Binary<File>),
    Zip(Box<Eu4Zip<R>>),
}

pub struct Eu4FsFile<R> {
    kind: Eu4FsFileKind<R>,
}

impl<R> Eu4FsFile<R>
where
    R: ReaderAt,
{
    pub fn kind(&self) -> &Eu4FsFileKind<R> {
        &self.kind
    }

    pub fn kind_mut(&mut self) -> &mut Eu4FsFileKind<R> {
        &mut self.kind
    }

    pub fn encoding(&self) -> Encoding {
        match &self.kind {
            Eu4FsFileKind::Text(_) => Encoding::Text,
            Eu4FsFileKind::Binary(_) => Encoding::Binary,
            Eu4FsFileKind::Zip(archive) => {
                if archive.is_text {
                    Encoding::TextZip
                } else {
                    Encoding::BinaryZip
                }
            }
        }
    }

    pub fn parse_save<Resolver>(&self, resolver: Resolver) -> Result<Eu4Save, Eu4Error>
    where
        Resolver: TokenResolver + Clone,
    {
        match &self.kind {
            Eu4FsFileKind::Text(file) => Ok(Eu4Modeller::from_reader(file, resolver)
                .with_encoding(Encoding::Text)
                .deserialize()?),
            Eu4FsFileKind::Binary(file) => file.as_ref().deserializer(resolver).deserialize(),
            Eu4FsFileKind::Zip(archive) => {
                let meta: Meta = archive.deserialize_entry(archive.meta, resolver.clone())?;
                let game: GameState = archive.deserialize_entry(archive.gamestate, resolver)?;
                Ok(Eu4Save { meta, game })
            }
        }
    }

    pub fn melt<Resolver, Writer>(
        &self,
        options: MeltOptions,
        resolver: Resolver,
        mut output: Writer,
    ) -> Result<MeltedDocument, Eu4Error>
    where
        Resolver: TokenResolver,
        Writer: Write,
    {
        match &self.kind {
            Eu4FsFileKind::Text(file) => {
                let mut file = file;
                file.seek(std::io::SeekFrom::Start(0))?;
                std::io::copy(&mut file, &mut output)?;
                Ok(MeltedDocument::new())
            }
            Eu4FsFileKind::Binary(file) => file.as_ref().melt(options, resolver, output),
            Eu4FsFileKind::Zip(zip) => zip.melt(options, resolver, output),
        }
    }
}

enum FileHeader {
    Text,
    Binary,
}

fn file_header(data: &[u8]) -> Option<(FileHeader, &[u8])> {
    if data.len() < TXT_HEADER.len() {
        return None;
    }

    let (header, rest) = data.split_at(TXT_HEADER.len());
    match header {
        TXT_HEADER => Some((FileHeader::Text, rest)),
        BIN_HEADER => Some((FileHeader::Binary, rest)),
        _ => None,
    }
}

pub struct Eu4Modeller<'obj, R: jomini::binary::TokenResolver> {
    reader: Box<dyn Read + 'obj>,
    resolver: R,
    encoding: Option<Encoding>,
}

impl<'obj, R: jomini::binary::TokenResolver> Eu4Modeller<'obj, R> {
    pub fn from_reader<Reader: Read + 'obj>(reader: Reader, resolver: R) -> Self {
        Eu4Modeller {
            reader: Box::new(reader),
            resolver,
            encoding: None,
        }
    }

    pub fn with_encoding(self, encoding: Encoding) -> Self {
        Eu4Modeller {
            encoding: Some(encoding),
            ..self
        }
    }

    pub fn encoding(&self) -> Encoding {
        self.encoding.unwrap_or(Encoding::Text)
    }

    pub fn deserialize<T>(&mut self) -> Result<T, Eu4Error>
    where
        T: DeserializeOwned,
    {
        T::deserialize(self)
    }
}

impl<'de, 'a: 'de, R: jomini::binary::TokenResolver> serde::de::Deserializer<'de>
    for &'a mut Eu4Modeller<'_, R>
{
    type Error = Eu4Error;

    fn deserialize_any<V>(self, _visitor: V) -> Result<V::Value, Self::Error>
    where
        V: serde::de::Visitor<'de>,
    {
        Err(Eu4Error::new(Eu4ErrorKind::DeserializeImpl {
            msg: String::from("only struct supported"),
        }))
    }

    fn deserialize_struct<V>(
        self,
        name: &'static str,
        fields: &'static [&'static str],
        visitor: V,
    ) -> Result<V::Value, Self::Error>
    where
        V: serde::de::Visitor<'de>,
    {
        let encoding = match self.encoding {
            Some(e) => e,
            None => {
                let mut header = [0u8; BIN_HEADER.len()];
                self.reader.read_exact(&mut header)?;
                let encoding = match file_header(&header) {
                    Some((FileHeader::Text, _)) => Encoding::Text,
                    Some((FileHeader::Binary, _)) => Encoding::Binary,
                    None => return Err(Eu4ErrorKind::UnknownHeader.into()),
                };
                self.encoding = Some(encoding);
                encoding
            }
        };

        if matches!(encoding, Encoding::Binary) {
            use jomini::binary::BinaryFlavor;
            let flavor = Eu4Flavor::new();
            let mut deser = flavor
                .deserializer()
                .from_reader(&mut self.reader, &self.resolver);
            Ok(deser.deserialize_struct(name, fields, visitor)?)
        } else {
            let mut deser = TextDeserializer::from_reader(&mut self.reader, Eu4Flavor::new());
            Ok(deser.deserialize_struct(name, fields, visitor)?)
        }
    }

    serde::forward_to_deserialize_any! {
        bool i8 i16 i32 i64 i128 u8 u16 u32 u64 u128 f32 f64 char str string
        bytes byte_buf option unit unit_struct newtype_struct seq tuple
        tuple_struct map enum identifier ignored_any
    }
}

enum CompressedReaderKind<R: Read> {
    Deflate(flate2::read::DeflateDecoder<R>),
    #[cfg(feature = "zstd_c")]
    ZstdC(zstd::stream::Decoder<'static, BufReader<R>>),
    #[cfg(feature = "zstd_rust")]
    ZstdRust(Box<zrip::FrameDecoder<R>>),
}

struct CompressedFileReader<R: Read> {
    reader: CompressedReaderKind<R>,
}

impl<R: Read> CompressedFileReader<R> {
    pub fn from_compressed(reader: R, compression: CompressionMethod) -> Result<Self, Eu4Error>
    where
        R: Read,
    {
        match compression {
            CompressionMethod::DEFLATE => {
                let inflater = flate2::read::DeflateDecoder::new(reader);
                Ok(CompressedFileReader {
                    reader: CompressedReaderKind::Deflate(inflater),
                })
            }
            #[cfg(any(feature = "zstd_c", feature = "zstd_rust"))]
            CompressionMethod::ZSTD => {
                #[cfg(feature = "zstd_c")]
                {
                    let inflater = zstd::Decoder::new(reader)?;
                    Ok(CompressedFileReader {
                        reader: CompressedReaderKind::ZstdC(inflater),
                    })
                }
                #[cfg(all(feature = "zstd_rust", not(feature = "zstd_c")))]
                {
                    let inflater = Box::new(zrip::FrameDecoder::new(reader));
                    Ok(CompressedFileReader {
                        reader: CompressedReaderKind::ZstdRust(inflater),
                    })
                }
            }
            _ => Err(Eu4ErrorKind::UnknownCompression.into()),
        }
    }
}

impl<R> std::io::Read for CompressedFileReader<R>
where
    R: Read,
{
    fn read(&mut self, buf: &mut [u8]) -> std::io::Result<usize> {
        match &mut self.reader {
            CompressedReaderKind::Deflate(reader) => reader.read(buf),
            #[cfg(feature = "zstd_c")]
            CompressedReaderKind::ZstdC(reader) => reader.read(buf),
            #[cfg(feature = "zstd_rust")]
            CompressedReaderKind::ZstdRust(reader) => reader.read(buf),
        }
    }
}

/// Name of the EU4 entry
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum Eu4FileEntryName {
    Gamestate,
    Meta,
    Ai,
}

impl Display for Eu4FileEntryName {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Eu4FileEntryName::Meta => write!(f, "meta"),
            Eu4FileEntryName::Gamestate => write!(f, "gamestate"),
            Eu4FileEntryName::Ai => write!(f, "ai"),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use jomini::{binary::FailedResolveStrategy, TextTape};
    use std::collections::HashMap;

    fn zip(entries: &[(&str, &[u8])]) -> Vec<u8> {
        let mut archive = rawzip::ZipArchiveWriter::new(Vec::new());
        for (name, data) in entries {
            let (mut entry, config) = archive
                .new_file(*name)
                .compression_method(CompressionMethod::DEFLATE)
                .start()
                .unwrap();
            let encoder =
                flate2::write::DeflateEncoder::new(&mut entry, flate2::Compression::default());
            let mut writer = config.wrap(encoder);
            writer.write_all(data).unwrap();
            let (encoder, descriptor) = writer.finish().unwrap();
            encoder.finish().unwrap();
            entry.finish(descriptor).unwrap();
        }
        archive.finish().unwrap()
    }

    const YES: &[u8] = &[0x0e, 0x00, 0x01];
    const QUOTED: &[u8] = &[0x0f, 0x00, 0x01, 0x00, b'a'];
    const EMPTY: &[u8] = &[0x03, 0x00, 0x04, 0x00];

    /// A binary entry of `key = value` followed by a `checksum = "a"`
    fn entry(key: u16, value: &[u8]) -> Vec<u8> {
        let mut data = BIN_HEADER.to_vec();
        for (key, value) in [(key, value), (0x3003, QUOTED)] {
            data.extend_from_slice(&key.to_le_bytes());
            data.extend_from_slice(&[0x01, 0x00]);
            data.extend_from_slice(value);
        }
        data
    }

    fn resolver() -> HashMap<u16, &'static str> {
        HashMap::from([
            (0x3000, "is_random_new_world"),
            (0x3001, "players_countries"),
            (0x3002, "ai"),
            (0x3003, "checksum"),
        ])
    }

    fn melt_entries(meta: &[u8], gamestate: &[u8], ai: &[u8]) -> String {
        let data = zip(&[("gamestate", gamestate), ("meta", meta), ("ai", ai)]);
        let file = Eu4File::from_slice(&data).unwrap();
        assert_eq!(file.encoding(), Encoding::BinaryZip);

        let mut output = Vec::new();
        let options = MeltOptions::new().on_failed_resolve(FailedResolveStrategy::Ignore);
        file.melt(options, resolver(), &mut output).unwrap();
        String::from_utf8(output).unwrap()
    }

    /// Melts only the `meta` entry of a zip of the given entries, returning
    /// the entry's encoding and the melted output
    fn melt_meta(meta: &[u8], gamestate: &[u8], ai: &[u8]) -> (Encoding, String) {
        let data = zip(&[("gamestate", gamestate), ("meta", meta), ("ai", ai)]);
        let file = Eu4File::from_slice(&data).unwrap();
        let Eu4SliceFileKind::Zip(zip) = file.kind() else {
            panic!("expected a zip");
        };

        let mut output = Vec::new();
        let meta = zip.meta().unwrap();
        let encoding = meta.encoding();
        meta.melt(MeltOptions::new(), resolver(), &mut output)
            .unwrap();
        (encoding, String::from_utf8(output).unwrap())
    }

    #[test]
    fn melt_separates_entries_ending_in_scalar() {
        let melted = melt_entries(
            &entry(0x3000, YES),
            &entry(0x3001, QUOTED),
            &entry(0x3002, EMPTY),
        );
        assert_eq!(
            melted,
            "EU4txt\nis_random_new_world=yes\nplayers_countries=\"a\"\nai={ }\nchecksum=\"a\""
        );

        let body = melted.strip_prefix("EU4txt\n").unwrap();
        let tape = TextTape::from_slice(body.as_bytes()).unwrap();
        let fields: Vec<_> = tape
            .windows1252_reader()
            .fields()
            .map(|(key, op, value)| (key.read_string(), op, value.read_string().ok()))
            .collect();
        assert_eq!(
            fields,
            vec![
                ("is_random_new_world".into(), None, Some("yes".into())),
                ("players_countries".into(), None, Some("a".into())),
                ("ai".into(), None, None),
                ("checksum".into(), None, Some("a".into())),
            ]
        );
    }

    #[test]
    fn melt_keeps_entries_ending_in_container_adjacent() {
        let melted = melt_entries(
            &entry(0x3000, EMPTY),
            &entry(0x3001, EMPTY),
            &entry(0x3002, YES),
        );
        assert_eq!(
            melted,
            "EU4txt\nis_random_new_world={ }players_countries={ }ai=yes\nchecksum=\"a\""
        );
    }

    #[test]
    fn melt_separates_scalar_without_equal() {
        let meta = [BIN_HEADER, &[0x00, 0x30], YES].concat();
        let melted = melt_entries(&meta, &entry(0x3001, EMPTY), &entry(0x3002, YES));
        assert_eq!(
            melted,
            "EU4txt\nis_random_new_world=yes\nplayers_countries={ }ai=yes\nchecksum=\"a\""
        );
    }

    #[test]
    fn melt_keeps_entry_ending_in_rgb_adjacent() {
        let mut rgb = vec![0x43, 0x02, 0x03, 0x00];
        for channel in 1..=3 {
            rgb.extend_from_slice(&[0x14, 0x00, channel, 0x00, 0x00, 0x00]);
        }
        rgb.extend_from_slice(&[0x04, 0x00]);

        let melted = melt_entries(
            &entry(0x3000, &rgb),
            &entry(0x3001, EMPTY),
            &entry(0x3002, YES),
        );
        let start = melted.find("is_random_new_world").unwrap();
        let end = melted.find("players_countries").unwrap();
        assert!(melted[start..end].ends_with('}'), "{melted}");
    }

    #[test]
    fn melt_ignores_skipped_keys_at_the_end_of_an_entry() {
        for (value, separator) in [(YES, "yes\n"), (EMPTY, "{ }")] {
            let mut meta = entry(0x3000, value);
            for skipped in [EMPTY, YES] {
                meta.extend_from_slice(&[0xff, 0x3f, 0x01, 0x00]);
                meta.extend_from_slice(skipped);
            }
            let melted = melt_entries(&meta, &entry(0x3001, EMPTY), &entry(0x3002, YES));
            assert_eq!(
                melted,
                format!(
                    "EU4txt\nis_random_new_world={separator}players_countries={{ }}ai=yes\nchecksum=\"a\""
                )
            );
        }
    }

    #[test]
    fn melt_writes_single_separator_around_empty_entry() {
        let melted = melt_entries(&entry(0x3000, YES), BIN_HEADER, &entry(0x3002, YES));
        assert_eq!(
            melted,
            "EU4txt\nis_random_new_world=yes\nai=yes\nchecksum=\"a\""
        );
    }

    #[test]
    fn melt_binary_meta_only() {
        let (encoding, melted) = melt_meta(
            &entry(0x3000, YES),
            &entry(0x3001, QUOTED),
            &entry(0x3002, EMPTY),
        );
        assert_eq!(encoding, Encoding::BinaryZip);
        assert_eq!(melted, "EU4txt\nis_random_new_world=yes\nchecksum=\"a\"");
    }

    #[test]
    fn melt_text_meta_only() {
        let meta = b"EU4txt\nis_random_new_world=yes\nchecksum=\"a\"\n";
        let (encoding, melted) = melt_meta(
            meta,
            b"EU4txt\nplayers_countries={ }\n",
            b"EU4txt\nai={ }\nchecksum=\"a\"\n",
        );
        assert_eq!(encoding, Encoding::TextZip);
        assert_eq!(melted.as_bytes(), meta);
    }

    #[test]
    fn deserialize_meta() {
        #[derive(serde::Deserialize)]
        struct Meta {
            is_random_new_world: bool,
        }

        let binary = entry(0x3000, YES);
        let text = b"EU4txt\nis_random_new_world=yes\nchecksum=\"a\"\n";
        for meta in [binary.as_slice(), text] {
            let data = zip(&[
                ("gamestate", BIN_HEADER),
                ("meta", meta),
                ("ai", BIN_HEADER),
            ]);
            let file = Eu4File::from_slice(&data).unwrap();
            let Eu4SliceFileKind::Zip(zip) = file.kind() else {
                panic!("expected a zip");
            };
            let meta: Meta = zip.meta().unwrap().deserialize(resolver()).unwrap();
            assert!(meta.is_random_new_world);
        }
    }

    #[test]
    fn copy_without_checksum_across_reads() {
        let body = "a=b\n".repeat(10_000);
        let data = format!("{body}checksum=\"{}\"", "0".repeat(32));
        let mut out = Vec::new();
        copy_without_checksum(data.as_bytes(), &mut out).unwrap();
        assert_eq!(out, body.trim_end_matches('\n').as_bytes());
    }

    #[test]
    fn melt_text_like_uncompressed_save() {
        // Like the game writes them, each entry ends in a checksum and not in
        // a line feed
        let data = zip(&[
            (
                "gamestate",
                b"EU4txt\nplayers_countries={\n}\nchecksum=\"b\"",
            ),
            ("meta", b"EU4txt\ndate=1444.11.11\nchecksum=\"a\""),
            ("ai", b"EU4txt\nai={\n}\nchecksum=\"c\""),
        ]);
        let file = Eu4File::from_slice(&data).unwrap();
        assert_eq!(file.encoding(), Encoding::TextZip);

        let mut output = Vec::new();
        file.melt(MeltOptions::new(), HashMap::<u16, &str>::new(), &mut output)
            .unwrap();
        assert_eq!(
            String::from_utf8(output).unwrap(),
            "EU4txt\ndate=1444.11.11\nplayers_countries={\n}\nai={\n}\nchecksum=\"c\""
        );
    }
}
