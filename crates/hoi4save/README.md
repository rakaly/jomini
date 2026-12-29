![ci](https://github.com/rakaly/jomini/workflows/ci/badge.svg) [![](https://docs.rs/hoi4save/badge.svg)](https://docs.rs/hoi4save) [![Version](https://img.shields.io/crates/v/hoi4save.svg?style=flat-square)](https://crates.io/crates/hoi4save)

# HOI4 Save

HOI4 Save is a library to ergonomically work with Hearts of Iron IV saves (plaintext + binary).

```rust
use hoi4save::{Encoding, Hoi4File};
use std::collections::HashMap;

let data = std::fs::read("assets/saves/1.10-normal-text.hoi4")?;
let file = Hoi4File::from_slice(&data)?;
assert_eq!(file.encoding(), Encoding::Plaintext);

let resolver = HashMap::<u16, &str>::new();
let save = file.parse_save(&resolver)?;
assert_eq!(save.player, Some("FRA".parse()?));
```

A binary save can be converted to plaintext

```rust
use hoi4save::{Hoi4File, MeltOptions};
use std::collections::HashMap;

let data = std::fs::read("assets/saves/1.10-ironman.hoi4")?;
let file = Hoi4File::from_slice(&data)?;
let resolver = HashMap::<u16, &str>::new();
let mut out = Vec::new();
file.melt(MeltOptions::new(), &resolver, &mut out)?;
```

## Binary Saves

Binary saves are supported, but not by default, as the token resolver can't be distributed, per PDS counsel.
