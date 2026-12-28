use crate::{SaveHeader, SaveHeaderKind, Vic3Error, Vic3ErrorKind, flavor::Vic3Flavor};
use jomini::{
    TextWriterBuilder,
    binary::{BinaryFlavor, FailedResolveStrategy, Token, TokenReader, TokenResolver},
    common::PdsDate,
};
use std::{
    collections::HashSet,
    io::{Cursor, Read, Write},
};

/// Output from melting a binary save to plaintext
#[derive(Debug, Default)]
pub struct MeltedDocument {
    unknown_tokens: HashSet<u16>,
}

impl MeltedDocument {
    pub fn new() -> Self {
        Self::default()
    }

    /// The list of unknown tokens that the provided resolver accumulated
    pub fn unknown_tokens(&self) -> &HashSet<u16> {
        &self.unknown_tokens
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct MeltOptions {
    verbatim: bool,
    on_failed_resolve: FailedResolveStrategy,
}

impl Default for MeltOptions {
    fn default() -> Self {
        Self::new()
    }
}

impl MeltOptions {
    pub fn new() -> Self {
        Self {
            verbatim: false,
            on_failed_resolve: FailedResolveStrategy::Ignore,
        }
    }

    pub fn verbatim(self, verbatim: bool) -> Self {
        MeltOptions { verbatim, ..self }
    }

    pub fn on_failed_resolve(self, on_failed_resolve: FailedResolveStrategy) -> Self {
        MeltOptions {
            on_failed_resolve,
            ..self
        }
    }
}

#[derive(Debug, Clone, Copy)]
enum FormatKind {
    Inactive,
    /// Fixed-point type holds whole numbers, in this block only
    F64EncodeAll,
    /// Also in the blocks inside this one
    F64EncodeNested,
    /// Fixed-point numbers in this block and those inside it, whatever the field
    FixedNested,
}

impl FormatKind {
    /// The format of the number or the block that a field holds, unless it is fixed-point
    ///
    /// The game has two numbers of 64 bits: a whole number, and a fixed-point number with five
    /// decimals. A binary save gives both the same type, so only the field tells them apart. For a
    /// new field, look in a text save that the game wrote: a whole number never has a decimal point
    /// there. Compare many values, as a fixed-point number can be whole. The code of the game that
    /// writes the field tells it too.
    #[inline]
    fn of_field(field: &str) -> Option<Self> {
        match field {
            "attacker_ending_manpower"
            | "attacker_starting_manpower"
            | "casualties_from_attrition_by_culture"
            | "casualties_from_attrition_by_front"
            | "casualties_from_battles_by_culture"
            | "casualties_from_battles_by_front"
            | "casualties_from_wars"
            | "current_manpower"
            | "defender_ending_manpower"
            | "defender_starting_manpower"
            | "dependents"
            | "fully_accepted_population_by_strata"
            | "interest_group_support_array"
            | "last_num_voters"
            | "last_votes"
            | "lower_strata_pops"
            | "loyalists_and_radicals"
            | "loyalists_decrease"
            | "loyalists_increase"
            | "loyalists_political_strength"
            | "manpower"
            | "middle_strata_pops"
            | "military_pol_str_by_culture"
            | "military_pol_str_by_religion_array"
            | "military_political_strength"
            | "non_discriminated_population_by_profession"
            | "non_discriminated_population_by_strata"
            | "num_births"
            | "num_casualties"
            | "num_dead"
            | "num_deaths"
            | "num_demoralized"
            | "num_literate"
            | "num_to_migrate"
            | "num_voters"
            | "num_wounded"
            | "political_movement_support"
            | "political_participants_by_culture"
            | "political_participants_by_religion_array"
            | "political_strength"
            | "pops"
            | "population_by_culture"
            | "population_by_profession"
            | "population_by_religion"
            | "population_by_religion_array"
            | "population_by_strata"
            | "population_data"
            | "population_eligible_voters"
            | "population_employable_qualifications"
            | "population_government_workforce"
            | "population_in_overseas_subjects"
            | "population_in_subjects"
            | "population_incorporated"
            | "population_incorporated_coastal"
            | "population_laborer_workforce"
            | "population_lower_strata"
            | "population_loyalists"
            | "population_middle_strata"
            | "population_military_workforce"
            | "population_political_participants"
            | "population_qualifications"
            | "population_radicals"
            | "population_salaried_workforce"
            | "population_slave_workforce"
            | "population_slaves"
            | "population_subsisting_workforce"
            | "population_total"
            | "population_total_coastal"
            | "population_unemployed_workforce"
            | "population_unincorporated"
            | "population_unincorporated_coastal"
            | "population_upper_strata"
            | "population_workforce_by_profession"
            | "primary_cultures_population"
            | "primary_cultures_standard_of_living"
            | "qualifying_workforce"
            | "radicals_decrease"
            | "radicals_increase"
            | "radicals_political_strength"
            | "raw_num_voters"
            | "raw_votes"
            | "salaried_working_adults"
            | "slave_standard_of_living"
            | "standard_of_living_by_culture"
            | "standard_of_living_by_religion_array"
            | "supporting_individuals"
            | "supporting_political_strength"
            | "total_pol_str_by_culture"
            | "total_pol_str_by_pop_type"
            | "total_pol_str_by_religion"
            | "total_political"
            | "total_wealth"
            | "transfer_literate"
            | "transfer_total"
            | "unemployed_working_adults"
            | "upper_strata_pops"
            | "vacancies_by_culture"
            | "vacancies_new_culture"
            | "votes"
            | "wealth_by_culture"
            | "wealth_by_religion_array"
            | "wealth_pol_str_by_pop_type"
            | "weekly_emigration"
            | "weekly_immigration"
            | "workforce"
            | "wounded_from_attrition_by_culture"
            | "wounded_from_attrition_by_front"
            | "wounded_from_battles_by_culture"
            | "wounded_from_battles_by_front" => Some(Self::F64EncodeAll),
            // Its `total` is a whole number, and only there
            "pop_by_religion_data" => Some(Self::F64EncodeNested),
            // Its `political_strength` is a fixed-point number, and only there
            "ig_strength" => Some(Self::FixedNested),
            _ => None,
        }
    }
}

#[derive(Debug, Default)]
struct Formatter {
    queued: Option<FormatKind>,
    depth: Vec<FormatKind>,
}

impl Formatter {
    #[inline]
    pub fn push(&mut self) {
        let next = match (self.queued.take(), self.depth.last()) {
            (Some(x), _) => x,
            (None, Some(x @ (FormatKind::F64EncodeNested | FormatKind::FixedNested))) => *x,
            _ => FormatKind::Inactive,
        };

        self.depth.push(next);
    }

    #[inline]
    pub fn pop(&mut self) {
        let _ = self.depth.pop();
    }

    #[inline]
    pub fn take_scalar(&mut self) -> FormatKind {
        match self.queued.take() {
            Some(x) => x,
            None => self.depth.last().copied().unwrap_or(FormatKind::Inactive),
        }
    }

    #[inline]
    fn queue(&mut self, field: &str) {
        self.queued = FormatKind::of_field(field)
            .filter(|_| !matches!(self.depth.last(), Some(FormatKind::FixedNested)));
    }

    #[inline]
    fn clear_queued(&mut self) {
        self.queued = None;
    }
}

pub(crate) fn melt<Reader, Writer, Resolver>(
    input: Reader,
    mut output: Writer,
    resolver: Resolver,
    options: MeltOptions,
    mut header: SaveHeader,
) -> Result<MeltedDocument, Vic3Error>
where
    Reader: Read,
    Writer: Write,
    Resolver: TokenResolver,
{
    let mut reader = TokenReader::new(input);

    let header_sink = Vec::new();
    let mut wtr = TextWriterBuilder::new()
        .indent_char(b'\t')
        .indent_factor(1)
        .from_writer(Cursor::new(header_sink));

    let mut unknown_tokens = HashSet::new();

    inner_melt(
        &mut reader,
        &mut wtr,
        &resolver,
        options,
        &mut unknown_tokens,
        true,
    )?;

    let mut data = wtr.into_inner().into_inner();
    data.push(b'\n');
    header.set_kind(SaveHeaderKind::Text);
    header.set_metadata_len(data.len() as u64);

    header.write(&mut output)?;
    output.write_all(&data)?;

    let mut wtr = TextWriterBuilder::new()
        .indent_char(b'\t')
        .indent_factor(1)
        .from_writer(output);

    inner_melt(
        &mut reader,
        &mut wtr,
        &resolver,
        options,
        &mut unknown_tokens,
        false,
    )?;

    Ok(MeltedDocument { unknown_tokens })
}

fn inner_melt<Writer, Resolver>(
    reader: &mut TokenReader<'_>,
    wtr: &mut jomini::TextWriter<Writer>,
    resolver: Resolver,
    options: MeltOptions,
    unknown_tokens: &mut HashSet<u16>,
    header: bool,
) -> Result<(), Vic3Error>
where
    Writer: Write,
    Resolver: TokenResolver,
{
    let flavor = Vic3Flavor::new();
    let mut known_number = false;
    let mut known_date = false;
    let mut quoted_buffer_enabled = false;
    let mut quoted_buffer: Vec<u8> = Vec::new();
    let mut formatter = Formatter::default();

    let mut has_read = false;
    while let Some(token) = reader.next()? {
        has_read = true;
        if !matches!(token, Token::Equal | Token::Open | Token::F64(_)) {
            formatter.clear_queued();
        }

        if quoted_buffer_enabled {
            if matches!(token, Token::Equal) {
                wtr.write_unquoted(&quoted_buffer)?;
            } else {
                wtr.write_quoted(&quoted_buffer)?;
            }
            quoted_buffer.clear();
            quoted_buffer_enabled = false;
        }

        match token {
            Token::Open => {
                formatter.push();
                wtr.write_start()?;
            }
            Token::Close => {
                formatter.pop();
                wtr.write_end()?;
                if header && wtr.depth() == 0 {
                    return Ok(());
                }
            }
            Token::I32(x) => {
                if known_number {
                    wtr.write_i32(x)?;
                    known_number = false;
                } else if known_date {
                    if let Some(date) = crate::Vic3Date::from_binary(x) {
                        wtr.write_date(date.game_fmt())?;
                    } else if options.on_failed_resolve != FailedResolveStrategy::Error {
                        wtr.write_i32(x)?;
                    } else {
                        return Err(Vic3Error::new(Vic3ErrorKind::InvalidDate(x)));
                    }
                    known_date = false;
                } else if let Some(date) = crate::Vic3Date::from_binary_heuristic(x) {
                    wtr.write_date(date.game_fmt())?;
                } else {
                    wtr.write_i32(x)?;
                }
            }
            Token::Quoted(x) => {
                if wtr.at_unknown_start() {
                    quoted_buffer_enabled = true;
                    quoted_buffer.extend_from_slice(x.as_bytes());
                } else if wtr.expecting_key() {
                    wtr.write_unquoted(x.as_bytes())?;
                } else {
                    wtr.write_quoted(x.as_bytes())?;
                }
            }
            Token::Unquoted(x) => {
                wtr.write_unquoted(x.as_bytes())?;
            }
            Token::F32(x) => wtr.write_f32(flavor.visit_f32(x))?,
            Token::F64(x) => match formatter.take_scalar() {
                FormatKind::Inactive | FormatKind::FixedNested => {
                    wtr.write_f64(flavor.visit_f64(x))?
                }
                FormatKind::F64EncodeAll | FormatKind::F64EncodeNested => {
                    wtr.write_f64((flavor.visit_f64(x) * 100_000.0).round())?
                }
            },
            Token::Id(x) => match resolver.resolve(x) {
                Some(id) => {
                    if !options.verbatim
                        && matches!(id, "ironman" | "is_ironman")
                        && wtr.expecting_key()
                    {
                        let mut next = reader.read()?;
                        if matches!(next, Token::Equal) {
                            next = reader.read()?;
                        }

                        if matches!(next, Token::Open) {
                            reader.skip_container()?;
                        }
                        continue;
                    }

                    known_number = id == "seed";
                    known_date = id == "real_date";
                    formatter.queue(id);
                    wtr.write_unquoted(id.as_bytes())?;
                }
                None => match options.on_failed_resolve {
                    FailedResolveStrategy::Error => {
                        return Err(Vic3ErrorKind::UnknownToken { token_id: x as u32 }.into());
                    }
                    FailedResolveStrategy::Ignore if wtr.expecting_key() => {
                        let mut next = reader.read()?;
                        if matches!(next, Token::Equal) {
                            next = reader.read()?;
                        }

                        if matches!(next, Token::Open) {
                            reader.skip_container()?;
                        }
                    }
                    _ => {
                        unknown_tokens.insert(x);
                        write!(wtr, "__unknown_0x{:x}", x)?;
                    }
                },
            },
            Token::Equal => {
                if wtr.at_array_value() {
                    wtr.start_mixed_mode();
                }

                wtr.write_operator(jomini::text::Operator::Equal)?
            }
            Token::U32(x) => wtr.write_u32(x)?,
            Token::U64(x) => wtr.write_u64(x)?,
            Token::Bool(x) => wtr.write_bool(x)?,
            Token::Rgb(x) => wtr.write_rgb(&x)?,
            Token::I64(x) => wtr.write_i64(x)?,
            Token::Lookup(x) => {
                return Err(Vic3ErrorKind::InvalidSyntax(format!(
                    "unsupported lookup token: {:x}",
                    x
                ))
                .into());
            }
        }
    }

    if has_read {
        wtr.inner().write_all(b"\n")?;
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::BasicTokenResolver;

    #[test]
    fn test_whole_numbers() {
        let tokens = b"0x3000 meta_data
0x3001 population_by_culture
0x3002 pop_by_religion_data
0x3003 total
0x3004 counters
0x3005 ig_strength
0x3006 political_strength";
        let resolver = BasicTokenResolver::from_text_lines(&tokens[..]).unwrap();
        let key = |id: u8| [id, 0x30, 0x01, 0x00];
        let number = [&[0x67, 0x01][..], &1234567i64.to_le_bytes()].concat();
        let (open, close) = ([0x03, 0x00], [0x04, 0x00]);
        #[rustfmt::skip]
        let data = [
            &key(0)[..], &open, &close,
            &key(1), &open, &number, &close,
            &key(2), &open,
                &open, &key(3), &number, &key(1), &open, &number, &close, &close,
            &close,
            &key(4), &open, &key(1), &[0x0c, 0x00, 0x03, 0x00, 0x00, 0x00], &close,
            &open, &number, &close,
            &key(3), &number,
            &key(5), &open, &open, &key(6), &number, &close, &close,
            &key(6), &number,
        ]
        .concat();

        let header = SaveHeader::from_slice(b"SAV0101a4d9d5da0000001a\n").unwrap();
        let mut out = Vec::new();
        melt(&data[..], &mut out, &resolver, MeltOptions::new(), header).unwrap();
        let out = String::from_utf8(out).unwrap();
        let body: Vec<_> = out.split_whitespace().skip(1).collect();
        assert_eq!(
            body.join(" "),
            "meta_data={ } \
             population_by_culture={ 1234567 } \
             pop_by_religion_data={ { total=1234567 population_by_culture={ 1234567 } } } \
             counters={ population_by_culture=3 } { 12.34567 } total=12.34567 \
             ig_strength={ { political_strength=12.34567 } } political_strength=1234567"
        );
    }
}
