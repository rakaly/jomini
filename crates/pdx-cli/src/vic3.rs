//! Vic3 support, with two research commands from the crate's old CLI:
//!
//! ```text
//! pdx stats  <save>   GDP, growth, GDP per capita, and standard of living
//!                     of the last played country over time
//! pdx market <save>   Goods prices in the last played country's states,
//!                     as its buildings paid them
//! ```

use crate::{Game, Result};
use std::{collections::BTreeMap, io::Write, path::Path};
use vic3save::{
    BasicTokenResolver, DeserializeVic3, FailedResolveStrategy, MeltOptions, Vic3File, Vic3Melt,
    markets::mean_prices, savefile::Vic3Save,
};

pub struct Vic3 {
    data: Vec<u8>,
    tokens: Vec<u8>,
}

impl Vic3 {
    pub fn open(path: &Path) -> Result<Self> {
        Ok(Self {
            data: std::fs::read(path)?,
            tokens: pdx_fixtures::tokens("vic3"),
        })
    }

    fn parse(&self) -> Result<Vic3Save> {
        let file = Vic3File::from_slice(self.data.as_slice())?;
        let resolver = BasicTokenResolver::from_text_lines(self.tokens.as_slice())?;
        Ok((&file).deserialize(resolver)?)
    }
}

impl Game for Vic3 {
    fn melt(&self, out: &mut dyn Write) -> Result<()> {
        let file = Vic3File::from_slice(self.data.as_slice())?;
        let resolver = BasicTokenResolver::from_text_lines(self.tokens.as_slice())?;
        let options = MeltOptions::new().on_failed_resolve(FailedResolveStrategy::Error);
        (&file).melt(options, resolver, out)?;
        Ok(())
    }

    fn debug(&self) -> Result<String> {
        let save = self.parse()?;
        Ok(format!("vic3 {}", save.meta_data.version))
    }

    fn extra(&self, command: &str, out: &mut dyn Write) -> Result<bool> {
        match command {
            "stats" => stats(&self.parse()?, out)?,
            "market" => market(&self.parse()?, out)?,
            _ => return Ok(false),
        }
        Ok(true)
    }
}

/// Write about one line per year: GDP in millions, GDP growth, GDP per capita,
/// standard of living, and growth of GDP per capita since the previous line. The
/// columns per capita are `-` if the people were not counted in the last 63 days.
fn stats(save: &Vic3Save, out: &mut dyn Write) -> Result<()> {
    let tag = save.get_last_played_country().definition.as_ref();
    let country = save.get_country(tag).ok_or("tag to be found")?;

    let population: BTreeMap<_, _> = country.pop_statistics.trend_population.iter().collect();
    let column = |x: Option<f64>| x.map_or("-".to_string(), |x| format!("{x:.2}"));

    let mut prev_gdpc = None;
    for (date, [gdp, gdp_growth, sol, _]) in country
        .gdp
        .iter()
        .zip_aligned(country.gdp.gdp_growth())
        .zip_aligned(country.avgsoltrend.iter())
        .zip_aligned(country.gdp.growth_rate(365))
        .flat()
    {
        let gdpc = population
            .range(..=date)
            .next_back()
            .filter(|(sampled, _)| sampled.days_until(&date) <= 63)
            .map(|(_, pop)| gdp / (pop / 100_000.0));
        let gdpc_growth = gdpc.zip(prev_gdpc).map(|(new, old)| new / old - 1.0);
        prev_gdpc = gdpc;
        writeln!(
            out,
            "{:?}\t{:.2}\t{:0.2}\t{}\t{:.2}\t{}",
            date,
            gdp / 1000000.0,
            gdp_growth,
            column(gdpc),
            sol,
            column(gdpc_growth),
        )?;
    }

    Ok(())
}

/// Write the mean price of each good that some building of the last played country trades alone.
/// The save has only the numbers of the goods, from 0 in `common/goods`.
fn market(save: &Vic3Save, out: &mut dyn Write) -> Result<()> {
    let tag = save.get_last_played_country().definition.as_ref();
    writeln!(out, "Market for country {}", tag)?;
    let country = save.get_country(tag).ok_or("tag to be found")?;
    let states = &country.states;
    let goods_prices = mean_prices(
        save.building_manager
            .database
            .values()
            .filter_map(|x| x.as_ref())
            .filter(|b| states.contains(&b.state))
            .flat_map(|b| b.trades()),
    );

    for (good, price) in goods_prices {
        writeln!(out, "{}: {price:.1}", good.value())?;
    }
    Ok(())
}
