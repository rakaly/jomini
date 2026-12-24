use super::Operator;
use crate::{
    ParserError, ParserSource, ReaderError, ReaderErrorKind, Scalar,
    data::is_boundary,
    util::{contains_zero_byte, count_chunk, leading_whitespace, repeat_byte},
};
use std::io::{self, Read};

/// Text token, the raw form of [TextToken](crate::text::TextToken)
///
/// This binary tokens contains the yielded raw tokens, and won't match open and
/// close tokens, nor does it make a determination if open and close represents
/// an array, object, or both.
#[derive(Debug, PartialEq, Eq, Clone, Copy)]
pub enum Token<'a> {
    /// '{' or '['
    Open,

    /// '{' or ']'
    Close,

    /// An operator (eg: `foo=bar`)
    Operator(Operator),

    /// value that is not surrounded by quotes
    Unquoted(Scalar<'a>),

    /// value that is quoted
    Quoted(Scalar<'a>),
}

/// The kind of a token, whose bytes are in the reader if it is a scalar.
#[derive(Debug, PartialEq, Eq, Clone, Copy)]
enum TokenKind {
    Open,
    Close,
    Operator(Operator),
    Unquoted,
    Quoted,
}

impl<'a> Token<'a> {
    /// Return as token as a scalar
    #[inline]
    pub fn as_scalar(&self) -> Option<Scalar<'a>> {
        match self {
            Token::Quoted(s) | Token::Unquoted(s) => Some(*s),
            _ => None,
        }
    }
}

const BOM: &[u8] = b"\xef\xbb\xbf";

#[derive(Debug)]
enum ParseState {
    None,
    /// The data so far is the start of a BOM.
    Bom,
    Quote,
    Unquoted,
}

/// Bytes between tokens that have no meaning. They are the ones that
/// [`TextDeserializer`](crate::TextDeserializer) skips, and a superset of the
/// ones that [`leading_whitespace`] skips.
#[inline(always)]
fn is_space(b: u8) -> bool {
    matches!(
        b,
        b' ' | b'\t' | b'\n' | b'\r' | b';' | b'\x08' | b'\x0b' | b'\x0c'
    )
}

/// What a scan of the window came to.
enum Step {
    Token(TokenKind),
    /// The data ended between two tokens.
    End,
    /// Scan for a token from the start of the window.
    Scan,
    /// The window ended first. Read more data after its last bytes, whose
    /// number is the second field, and continue at an offset into them, the
    /// third field.
    Refill(ParseState, usize, usize),
}

/// Scan a [Read] implementation for text [Token]s
///
/// Example of computing the max nesting depth using a [TokenReader].
///
/// ```rust
/// use jomini::text::{TokenReader, Token};
/// let data = b"foo={{ id=3 } {} { id = 4 }}";
/// let mut reader = TokenReader::new(&data[..]);
/// let mut max_depth = 0;
/// let mut current_depth = 0;
/// while let Some(token) = reader.next()? {
///   match token {
///     Token::Open => {
///       current_depth += 1;
///       max_depth = max_depth.max(current_depth);
///     }
///     Token::Close => current_depth -= 1,
///     _ => {}
///   }
/// }
/// assert_eq!(max_depth, 2);
/// # Ok::<(), jomini::text::ReaderError>(())
/// ```
///
/// Unlike a [TextTape](crate::TextTape), which will skip ghost objects, pair
/// open and close tokens together, and recognize if a container is an object,
/// array, or mixed -- the tokens yielded from a [TokenReader] are not fully
/// formed. This is a much more raw view of the data that can be used to
/// construct higher level parsers and deserializers that operate over a stream
/// of data.
///
/// `TokenReader` uses a low-level parsing model that is optimized for large
/// save files. It returns raw tokens and does not provide all of the
/// normalization of [`TextTape`](crate::TextTape). For example, it does not
/// skip ghost objects, pair open and close tokens, or identify container
/// types.
///
/// [TokenReader] operates over a fixed size buffer, so using a
/// [BufRead](std::io::BufRead) affords no benefits. An error will be returned
/// for tokens that are impossible to fit within the buffer (eg: if the provided
/// with 100 byte buffer but there is a binary string that is 101 bytes long).
#[derive(Debug)]
pub struct TokenReader<'a> {
    source: ParserSource<'a>,
    /// Whether the start of the data was checked for a BOM
    bom_checked: bool,

    // The bytes of the last scalar. They are valid until the source refills, so
    // they are only read for the token that was just scanned.
    scalar_start: *const u8,
    scalar_len: usize,
}

impl<'a> TokenReader<'a> {
    /// Read from a byte slice without memcpy's
    #[inline]
    pub fn from_slice(data: &'a [u8]) -> Self {
        Self::from_source(ParserSource::from_slice(data))
    }

    /// Create a new text reader
    #[inline]
    pub fn new<R>(reader: R) -> Self
    where
        R: Read + 'a,
    {
        Self::from_source(ParserSource::from_reader(reader))
    }

    /// Construct a text reader with a caller-provided streaming buffer.
    #[inline]
    pub fn from_reader_with_buf<R>(reader: R, buffer: Vec<u8>) -> Self
    where
        R: Read + 'a,
    {
        Self::from_source(ParserSource::from_reader_with_buf(reader, buffer))
    }

    /// Create a token reader from an existing parser source.
    #[inline]
    pub fn from_source(source: ParserSource<'a>) -> Self {
        TokenReader {
            source,
            bom_checked: false,
            scalar_start: std::ptr::dangling(),
            scalar_len: 0,
        }
    }

    /// Returns the byte position of the data stream that has been processed.
    ///
    /// The space that ends an unquoted scalar is processed with it.
    ///
    /// ```rust
    /// use jomini::{Scalar, text::{TokenReader, Token}};
    /// let mut reader = TokenReader::new(&b"date=1444.11.11"[..]);
    /// assert_eq!(reader.read().unwrap(), Token::Unquoted(Scalar::new(b"date")));
    /// assert_eq!(reader.position(), 4);
    /// ```
    #[inline]
    pub fn position(&self) -> usize {
        self.source.position()
    }

    #[inline]
    fn advance(&mut self, amt: usize) {
        let advanced = self.source.advance(amt);
        debug_assert!(advanced);
    }

    /// # Safety
    ///
    /// `window_start` must be the start of the current window, and `ptr` must
    /// be in the window or at its end.
    #[inline]
    unsafe fn advance_to(&mut self, window_start: *const u8, ptr: *const u8) {
        // SAFETY: the caller passes pointers into one window.
        let amt = unsafe { ptr.offset_from(window_start) as usize };
        self.advance(amt);
    }

    #[inline]
    fn window_ptrs(&self) -> (*const u8, *const u8) {
        let window = self.source.window();
        let start = window.as_ptr();
        // SAFETY: the end of the window is one past its last byte.
        (start, unsafe { start.add(window.len()) })
    }

    /// Record the bytes of the scalar that [`scalar_data`](Self::scalar_data)
    /// returns.
    ///
    /// # Safety
    ///
    /// `start <= end`, and both must be within, or one past, the bytes that the
    /// buffer of the source holds since the last refill. The bytes can already
    /// be consumed.
    #[inline]
    unsafe fn set_scalar(&mut self, start: *const u8, end: *const u8) {
        debug_assert!(start <= end);
        self.scalar_start = start;
        // SAFETY: both pointers are in one buffer.
        self.scalar_len = unsafe { end.offset_from(start) as usize };
    }

    #[inline]
    fn scalar_data(&self) -> Scalar<'_> {
        // SAFETY: this is called right after the scan that set the scalar, so
        // the source has not been refilled since. The scalar borrows the reader,
        // and a refill needs it mutably.
        Scalar::new(unsafe { std::slice::from_raw_parts(self.scalar_start, self.scalar_len) })
    }

    #[inline]
    fn token_from_kind(&self, kind: TokenKind) -> Token<'_> {
        match kind {
            TokenKind::Open => Token::Open,
            TokenKind::Close => Token::Close,
            TokenKind::Operator(op) => Token::Operator(op),
            TokenKind::Unquoted => Token::Unquoted(self.scalar_data()),
            TokenKind::Quoted => Token::Quoted(self.scalar_data()),
        }
    }

    #[cold]
    #[inline(always)]
    fn parser_error(&self, e: ParserError) -> ReaderError {
        let kind = match e {
            ParserError::Io(io::ErrorKind::UnexpectedEof) => ReaderErrorKind::Eof,
            ParserError::BufferTooSmall => ReaderErrorKind::BufferTooSmall,
            ParserError::Io(kind) => ReaderErrorKind::Read(kind),
        };
        ReaderError::new(self.position(), kind)
    }

    /// # Safety
    ///
    /// `carry_over` must not exceed the length of the window, nor `offset` the
    /// carry over.
    unsafe fn refill_step(
        &mut self,
        state: ParseState,
        carry_over: usize,
        offset: usize,
    ) -> Result<Step, ReaderError> {
        unsafe {
            let (window_start, window_end) = self.window_ptrs();
            self.advance_to(window_start, window_end.sub(carry_over));
            match self.source.refill() {
                Ok(0) => match state {
                    ParseState::None => {
                        // if we carried over data that isn't a comment, we
                        // should have made forward progress.
                        if carry_over == 0 || self.source.window().first() == Some(&b'#') {
                            self.advance(carry_over);
                            Ok(Step::End)
                        } else {
                            Err(self.eof_error())
                        }
                    }
                    ParseState::Bom => {
                        self.bom_checked = true;
                        Ok(Step::Scan)
                    }
                    ParseState::Quote => Err(self.eof_error()),
                    ParseState::Unquoted => {
                        let (start, end) = self.window_ptrs();
                        self.advance_to(start, end);
                        self.set_scalar(start, end);
                        Ok(Step::Token(TokenKind::Unquoted))
                    }
                },
                Ok(_) => match state {
                    ParseState::None | ParseState::Bom => Ok(Step::Scan),
                    ParseState::Quote => {
                        let (window_start, end) = self.window_ptrs();
                        let mut ptr = window_start.add(offset);

                        while ptr < end {
                            if *ptr == b'\\' {
                                // resume at an escape whose byte isn't read yet
                                if end.offset_from(ptr) < 2 {
                                    break;
                                }
                                ptr = ptr.add(2);
                            } else if *ptr != b'"' {
                                ptr = ptr.add(1);
                            } else {
                                self.advance_to(window_start, ptr.add(1));
                                self.set_scalar(window_start, ptr);
                                return Ok(Step::Token(TokenKind::Quoted));
                            }
                        }

                        // buffer or prior read too small
                        let len = self.source.window_len();
                        let offset = ptr.offset_from(window_start) as usize;
                        Ok(Step::Refill(ParseState::Quote, len, offset))
                    }
                    ParseState::Unquoted => {
                        let (window_start, end) = self.window_ptrs();
                        let mut ptr = window_start.add(offset);
                        while ptr < end {
                            if !is_boundary(*ptr) {
                                ptr = ptr.add(1);
                            } else {
                                return Ok(self.finish_unquoted(window_start, window_start, ptr));
                            }
                        }

                        // buffer or prior read too small
                        let len = self.source.window_len();
                        Ok(Step::Refill(ParseState::Unquoted, len, len))
                    }
                },
                Err(e) => Err(self.parser_error(e)),
            }
        }
    }

    /// The slow path of [`next_kind_opt`](Self::next_kind_opt), which also reads
    /// more data. A reader can return one byte at a time, so this loops and
    /// doesn't recurse.
    fn next_kind_fallback(&mut self) -> Result<Option<TokenKind>, ReaderError> {
        let mut step = Step::Scan;
        loop {
            step = match step {
                Step::Token(kind) => return Ok(Some(kind)),
                Step::End => return Ok(None),
                Step::Scan => self.scan_window(),
                // SAFETY: both steps give lengths within the window.
                Step::Refill(state, carry_over, offset) => unsafe {
                    self.refill_step(state, carry_over, offset)?
                },
            };
        }
    }

    /// Consume an unquoted scalar and, like the fast path, a space after it.
    ///
    /// # Safety
    ///
    /// `ptr` must be the boundary within the window that ends the scalar, and
    /// `start` its first byte.
    #[inline]
    unsafe fn finish_unquoted(
        &mut self,
        window_start: *const u8,
        start: *const u8,
        ptr: *const u8,
    ) -> Step {
        unsafe {
            self.advance_to(window_start, ptr.add(usize::from(*ptr == b' ')));
            self.set_scalar(start, ptr);
        }
        Step::Token(TokenKind::Unquoted)
    }

    #[inline(always)]
    fn scan_window(&mut self) -> Step {
        unsafe {
            let (window_start, end) = self.window_ptrs();
            let mut ptr = window_start;

            loop {
                if ptr == end {
                    return Step::Refill(ParseState::None, 0, 0);
                }

                match *ptr {
                    c if is_space(c) => ptr = ptr.add(1),
                    b'#' => {
                        let start_ptr = ptr;
                        loop {
                            ptr = ptr.add(1);
                            if ptr == end {
                                let carry_over = end.offset_from(start_ptr) as usize;
                                return Step::Refill(ParseState::None, carry_over, 0);
                            } else if *ptr == b'\n' {
                                break;
                            }
                        }
                    }
                    b'{' => {
                        self.advance_to(window_start, ptr.add(1));
                        return Step::Token(TokenKind::Open);
                    }
                    b'}' => {
                        self.advance_to(window_start, ptr.add(1));
                        return Step::Token(TokenKind::Close);
                    }
                    b'"' => {
                        ptr = ptr.add(1);
                        let start_ptr = ptr;
                        loop {
                            if ptr == end {
                                let carry_over = end.offset_from(start_ptr) as usize;
                                return Step::Refill(ParseState::Quote, carry_over, carry_over);
                            }

                            if *ptr == b'\\' {
                                let advance = end.offset_from(ptr).min(2);
                                ptr = ptr.offset(advance);
                                if ptr == end {
                                    let carry_over = end.offset_from(start_ptr) as usize;
                                    return Step::Refill(
                                        ParseState::Quote,
                                        carry_over,
                                        carry_over - (2 - advance as usize),
                                    );
                                }
                            } else if *ptr != b'"' {
                                ptr = ptr.add(1);
                            } else {
                                self.advance_to(window_start, ptr.add(1));
                                self.set_scalar(start_ptr, ptr);
                                return Step::Token(TokenKind::Quoted);
                            }
                        }
                    }
                    b'@' => {
                        let start_ptr = ptr;
                        ptr = ptr.add(1);
                        if ptr == end {
                            return Step::Refill(ParseState::None, 1, 0);
                        }

                        if *ptr == b'[' {
                            ptr = ptr.add(1);
                            loop {
                                if ptr == end {
                                    let carry_over = end.offset_from(start_ptr) as usize;
                                    return Step::Refill(ParseState::None, carry_over, 0);
                                } else if *ptr == b']' {
                                    ptr = ptr.add(1);
                                    self.advance_to(window_start, ptr);
                                    self.set_scalar(start_ptr, ptr);
                                    return Step::Token(TokenKind::Unquoted);
                                } else {
                                    ptr = ptr.add(1);
                                }
                            }
                        } else {
                            loop {
                                if ptr == end {
                                    let carry_over = end.offset_from(start_ptr) as usize;
                                    return Step::Refill(
                                        ParseState::Unquoted,
                                        carry_over,
                                        carry_over,
                                    );
                                } else if !is_boundary(*ptr) {
                                    ptr = ptr.add(1);
                                } else {
                                    return self.finish_unquoted(window_start, start_ptr, ptr);
                                }
                            }
                        }
                    }
                    b'=' => {
                        ptr = ptr.add(1);
                        if ptr == end {
                            return Step::Refill(ParseState::None, 1, 0);
                        } else if *ptr != b'=' {
                            self.advance_to(window_start, ptr);
                            return Step::Token(TokenKind::Operator(Operator::Equal));
                        } else {
                            self.advance_to(window_start, ptr.add(1));
                            return Step::Token(TokenKind::Operator(Operator::Exact));
                        }
                    }
                    b'<' => {
                        ptr = ptr.add(1);
                        if ptr == end {
                            return Step::Refill(ParseState::None, 1, 0);
                        } else if *ptr != b'=' {
                            self.advance_to(window_start, ptr);
                            return Step::Token(TokenKind::Operator(Operator::LessThan));
                        } else {
                            self.advance_to(window_start, ptr.add(1));
                            return Step::Token(TokenKind::Operator(Operator::LessThanEqual));
                        }
                    }
                    b'!' => {
                        ptr = ptr.add(1);
                        if ptr == end {
                            return Step::Refill(ParseState::None, 1, 0);
                        }

                        if *ptr == b'=' {
                            ptr = ptr.add(1);
                        }

                        self.advance_to(window_start, ptr);
                        return Step::Token(TokenKind::Operator(Operator::NotEqual));
                    }
                    b'?' => {
                        ptr = ptr.add(1);
                        if ptr == end {
                            return Step::Refill(ParseState::None, 1, 0);
                        }

                        if *ptr == b'=' {
                            ptr = ptr.add(1);
                        }

                        self.advance_to(window_start, ptr);
                        return Step::Token(TokenKind::Operator(Operator::Exists));
                    }
                    b'>' => {
                        ptr = ptr.add(1);
                        if ptr == end {
                            return Step::Refill(ParseState::None, 1, 0);
                        }

                        if *ptr != b'=' {
                            self.advance_to(window_start, ptr);
                            return Step::Token(TokenKind::Operator(Operator::GreaterThan));
                        } else {
                            self.advance_to(window_start, ptr.add(1));
                            return Step::Token(TokenKind::Operator(Operator::GreaterThanEqual));
                        }
                    }
                    // The bytes of a BOM are letters in Windows-1252, so they
                    // are only a BOM at the very start.
                    b'\xef'
                        if !self.bom_checked
                            && ptr == window_start
                            && self.source.position() == 0 =>
                    {
                        let window = self.source.window();
                        if window.starts_with(BOM) {
                            ptr = ptr.add(BOM.len());
                        } else if BOM.starts_with(window) {
                            let len = window.len();
                            return Step::Refill(ParseState::Bom, len, 0);
                        }
                        self.bom_checked = true;
                    }
                    _ => {
                        let start_ptr = ptr;
                        loop {
                            ptr = ptr.add(1);
                            if ptr == end {
                                let carry_over = end.offset_from(start_ptr) as usize;
                                return Step::Refill(ParseState::Unquoted, carry_over, carry_over);
                            } else if is_boundary(*ptr) {
                                return self.finish_unquoted(window_start, start_ptr, ptr);
                            }
                        }
                    }
                }
            }
        }
    }

    #[inline]
    fn next_kind_opt(&mut self) -> Result<Option<TokenKind>, ReaderError> {
        unsafe {
            let (window_start, end) = self.window_ptrs();
            let mut ptr = window_start;

            if end.offset_from(ptr) < 9 {
                return self.next_kind_fallback();
            }

            // 3.4 million newlines followed by an average of 3.3 tabs
            let data = ptr.cast::<u64>().read_unaligned().to_le();
            ptr = ptr.add(leading_whitespace(data) as usize);

            // unquoted values are by far the most frequent token (~72% in
            // eu4 saves), so dispatch on them first. Loop unrolling minimizes
            // accesses to the boundary lookup table.
            if matches!(*ptr, b'a'..=b'z' | b'0'..=b'9' | b'A'..=b'Z' | b'-') {
                let start_ptr = ptr;
                let mut opt_ptr = start_ptr.add(1);
                while end.offset_from(opt_ptr) > 8 {
                    for _ in 0..8 {
                        if is_boundary(*opt_ptr) {
                            self.advance_to(window_start, opt_ptr);
                            self.set_scalar(start_ptr, opt_ptr);

                            // for space delimited arrays, advance one
                            if *opt_ptr == b' ' {
                                self.advance(1);
                            }

                            return Ok(Some(TokenKind::Unquoted));
                        }
                        opt_ptr = opt_ptr.add(1);
                    }
                }

                // optimization failed, fallback to inner parsing loop
            } else if *ptr == b'{' {
                self.advance_to(window_start, ptr.add(1));
                return Ok(Some(TokenKind::Open));
            } else if *ptr == b'}' {
                self.advance_to(window_start, ptr.add(1));
                return Ok(Some(TokenKind::Close));
            } else if *ptr == b'\"' {
                let start_ptr = ptr.add(1);
                let mut opt_ptr = start_ptr;
                let mut escaped = false;
                while end.offset_from(opt_ptr) > 8 {
                    let data = opt_ptr.cast::<u64>().read_unaligned().to_le();
                    escaped |= contains_zero_byte(data ^ repeat_byte(b'\\'));

                    // http://0x80.pl/notesen/2023-03-06-swar-find-any.html#faster-swar-procedure
                    let mask = repeat_byte(0x7f);
                    let lobits = data & mask;
                    let x0 = (lobits ^ repeat_byte(b'\"')) + mask;
                    let t0 = x0 | data;
                    let t1 = t0 & repeat_byte(0x80);
                    let t2 = t1 ^ repeat_byte(0x80);

                    if t2 != 0 {
                        let quote_ind = t2.trailing_zeros() >> 3;

                        if !escaped {
                            opt_ptr = opt_ptr.add(quote_ind as usize);
                            self.advance_to(window_start, opt_ptr.add(1));
                            self.set_scalar(start_ptr, opt_ptr);
                            return Ok(Some(TokenKind::Quoted));
                        } else {
                            break;
                        }
                    } else {
                        opt_ptr = opt_ptr.add(8);
                    }
                }

                // optimization failed, fallback to inner parsing loop
            } else if *ptr == b'=' {
                // `=` is the most common operator; handle the single-byte Equal
                // case inline so it doesn't round-trip through the fallback loop.
                let next = ptr.add(1);
                if next != end && *next != b'=' {
                    self.advance_to(window_start, next);
                    return Ok(Some(TokenKind::Operator(Operator::Equal)));
                }
                // `==` (Exact) or `=` at the window edge: defer to fallback
            }

            self.next_kind_fallback()
        }
    }

    /// Advance a given number of bytes and return them.
    ///
    /// The internal buffer must be large enough to accomodate all bytes.
    ///
    /// ```rust
    /// use jomini::text::{TokenReader, ReaderErrorKind};
    /// let mut reader = TokenReader::new(&b"EU4txt"[..]);
    /// assert_eq!(reader.read_bytes(6).unwrap(), &b"EU4txt"[..]);
    /// assert!(matches!(reader.read_bytes(1).unwrap_err().kind(), ReaderErrorKind::Eof));
    /// ```
    #[inline]
    pub fn read_bytes(&mut self, bytes: usize) -> Result<&[u8], ReaderError> {
        while self.source.window_len() < bytes {
            match self.source.refill() {
                Ok(0) => return Err(self.eof_error()),
                Ok(_) => {}
                Err(e) => return Err(self.parser_error(e)),
            }
        }

        match self.source.take_bytes(bytes) {
            Ok(data) => Ok(data),
            Err(_) => unreachable!("read_bytes ensured bytes are available"),
        }
    }

    /// Advance through the containing block until the closing token is consumed
    ///
    /// ```rust
    /// use jomini::{Scalar, text::{TokenReader, Token, Operator}};
    /// let mut reader = TokenReader::new(&b"foo={{bar={}}} qux=1"[..]);
    /// assert_eq!(reader.read().unwrap(), Token::Unquoted(Scalar::new(b"foo")));
    /// assert_eq!(reader.read().unwrap(), Token::Operator(Operator::Equal));
    /// assert_eq!(reader.read().unwrap(), Token::Open);
    /// assert!(reader.skip_container().is_ok());
    /// assert_eq!(reader.read().unwrap(), Token::Unquoted(Scalar::new(b"qux")));
    /// assert_eq!(reader.read().unwrap(), Token::Operator(Operator::Equal));
    /// assert_eq!(reader.read().unwrap(), Token::Unquoted(Scalar::new(b"1")));
    /// ```
    #[inline]
    pub fn skip_container(&mut self) -> Result<(), ReaderError> {
        enum SkipState {
            None,
            Quote,
            Comment,
        }

        let mut state = SkipState::None;
        let mut depth = 1;
        let (mut window_start, mut end) = self.window_ptrs();
        let mut ptr = window_start;
        loop {
            unsafe {
                'refill: loop {
                    match state {
                        SkipState::None => 'new_state: loop {
                            while end.offset_from(ptr) > 8 {
                                // process 8 bytes at a time, which reduced
                                // latency of this function in EU4 saves by 50%
                                // (a 7% reduction overall).
                                let data = ptr.cast::<u64>().read_unaligned();
                                let has_quote = contains_zero_byte(data ^ repeat_byte(b'"'));
                                let has_comment = contains_zero_byte(data ^ repeat_byte(b'#'));
                                if has_quote || has_comment {
                                    break;
                                }

                                let has_close = contains_zero_byte(data ^ repeat_byte(b'}'));
                                let closes = if has_close {
                                    count_chunk(data, b'}') as i32
                                } else {
                                    0
                                };

                                let new_depth = depth - closes;
                                if new_depth < 1 {
                                    break;
                                }
                                depth = new_depth;

                                let has_open = contains_zero_byte(data ^ repeat_byte(b'{'));
                                let opens = if has_open {
                                    count_chunk(data, b'{') as i32
                                } else {
                                    0
                                };

                                depth += opens;
                                ptr = ptr.add(8);
                            }

                            if ptr == end {
                                break 'refill;
                            }

                            let val = *ptr;
                            ptr = ptr.add(1);
                            match val {
                                b'{' => depth += 1,
                                b'}' => {
                                    depth -= 1;
                                    if depth == 0 {
                                        self.advance_to(window_start, ptr);
                                        return Ok(());
                                    }
                                }
                                b'"' => {
                                    state = SkipState::Quote;
                                    break 'new_state;
                                }
                                b'#' => {
                                    state = SkipState::Comment;
                                    break 'new_state;
                                }
                                _ => {}
                            }
                        },
                        SkipState::Quote => loop {
                            if ptr == end {
                                break 'refill;
                            }

                            if *ptr == b'\\' {
                                if end.offset_from(ptr) <= 2 {
                                    break 'refill;
                                }
                                ptr = ptr.add(2);
                            } else if *ptr != b'"' {
                                ptr = ptr.add(1);
                            } else {
                                ptr = ptr.add(1);
                                state = SkipState::None;
                                break;
                            }
                        },
                        SkipState::Comment => loop {
                            if ptr == end {
                                break 'refill;
                            }

                            if *ptr == b'\n' {
                                ptr = ptr.add(1);
                                state = SkipState::None;
                                break;
                            }

                            ptr = ptr.add(1)
                        },
                    }
                }
            }

            unsafe {
                self.advance_to(window_start, ptr);
            }
            match self.source.refill() {
                Ok(0) => return Err(self.eof_error()),
                Err(e) => return Err(self.parser_error(e)),
                Ok(_) => {
                    (window_start, end) = self.window_ptrs();
                    ptr = window_start;
                }
            }
        }
    }

    /// Skip any trailing data associated with the unquoted value. Useful for
    /// skipping an unquoted value that may be serving as a header.
    ///
    /// In the below example the `rgb { 1 2 3 }` will first be parsed as
    /// unquoted `rgb`, but the `{ 1 2 3 }` needs to be skipped as well as it is
    /// tied to `rgb`.
    ///
    /// ```rust
    /// use jomini::{Scalar, text::{TokenReader, Token, Operator}};
    /// let mut reader = TokenReader::new(&b"color = rgb { 1 2 3 }  foo=bar"[..]);
    /// assert_eq!(reader.read().unwrap(), Token::Unquoted(Scalar::new(b"color")));
    /// assert_eq!(reader.read().unwrap(), Token::Operator(Operator::Equal));
    /// assert_eq!(reader.read().unwrap(), Token::Unquoted(Scalar::new(b"rgb")));
    /// assert!(reader.skip_unquoted_value().is_ok());
    /// assert_eq!(reader.read().unwrap(), Token::Unquoted(Scalar::new(b"foo")));
    /// assert_eq!(reader.read().unwrap(), Token::Operator(Operator::Equal));
    /// assert_eq!(reader.read().unwrap(), Token::Unquoted(Scalar::new(b"bar")));
    /// ```
    #[inline]
    pub fn skip_unquoted_value(&mut self) -> Result<(), ReaderError> {
        loop {
            unsafe {
                let (window_start, end) = self.window_ptrs();
                let mut ptr = window_start;

                if end.offset_from(ptr) >= 4 {
                    let word = ptr.cast::<u32>().read_unaligned().to_le();

                    // 50% of EU4 values followed by this whitespace sequence
                    if word == 0x0909090A {
                        // \n\t\t\t
                        ptr = ptr.add(4);
                    }
                }

                while ptr < end {
                    match *ptr {
                        b'{' => {
                            self.advance_to(window_start, ptr.add(1));
                            return self.skip_container();
                        }
                        c if is_space(c) => ptr = ptr.add(1),
                        _ => return Ok(()),
                    }
                }

                self.advance_to(window_start, end);
                match self.source.refill() {
                    Ok(0) => return Ok(()),
                    Err(e) => return Err(self.parser_error(e)),
                    Ok(_) => {}
                }
            }
        }
    }

    /// Consume the token reader and return the parser source.
    #[inline]
    pub fn into_source(self) -> ParserSource<'a> {
        self.source
    }

    /// Read the next token in the stream. Will error if not enough data remains
    /// to decode a token.
    ///
    /// ```rust
    /// use jomini::{Scalar, text::{TokenReader, Token, ReaderErrorKind, Operator}};
    /// let mut reader = TokenReader::new(&b"date=1444.11.11"[..]);
    /// assert_eq!(reader.read().unwrap(), Token::Unquoted(Scalar::new(b"date")));
    /// assert_eq!(reader.read().unwrap(), Token::Operator(Operator::Equal));
    /// assert_eq!(reader.read().unwrap(), Token::Unquoted(Scalar::new(b"1444.11.11")));
    /// assert!(matches!(reader.read().unwrap_err().kind(), ReaderErrorKind::Eof));
    /// ```
    #[inline]
    pub fn read(&mut self) -> Result<Token<'_>, ReaderError> {
        match self.next_kind()? {
            Some(kind) => Ok(self.token_from_kind(kind)),
            None => Err(self.eof_error()),
        }
    }

    /// Read a token, returning none when all the data has been consumed
    ///
    /// ```rust
    /// use jomini::{Scalar, text::{TokenReader, Token, Operator}};
    /// let mut reader = TokenReader::new(&b"date=1444.11.11"[..]);
    /// assert_eq!(reader.read().unwrap(), Token::Unquoted(Scalar::new(b"date")));
    /// assert_eq!(reader.read().unwrap(), Token::Operator(Operator::Equal));
    /// assert_eq!(reader.read().unwrap(), Token::Unquoted(Scalar::new(b"1444.11.11")));
    /// assert_eq!(reader.next().unwrap(), None);
    /// ```
    #[inline]
    #[allow(clippy::should_implement_trait)]
    pub fn next(&mut self) -> Result<Option<Token<'_>>, ReaderError> {
        let kind = self.next_kind()?;
        Ok(kind.map(|kind| self.token_from_kind(kind)))
    }

    #[inline]
    fn next_kind(&mut self) -> Result<Option<TokenKind>, ReaderError> {
        self.next_kind_opt()
    }

    #[cold]
    #[inline(never)]
    pub(crate) fn eof_error(&self) -> ReaderError {
        ReaderError::new(self.position(), ReaderErrorKind::Eof)
    }
}

#[cfg(test)]
mod test {
    use super::*;
    use rstest::*;

    #[rstest]
    #[case(b"\"hello world\"")]
    #[case(b" \"hello world\"")]
    #[case(b"  \"hello world\"")]
    #[case(b"\t\"hello world\"")]
    #[case(b"\t\t\"hello world\"")]
    #[case(b"\r\n\"hello world\"")]
    #[case(b"\r\n\r\n\"hello world\"")]
    #[case(b"\n\"hello world\"")]
    #[case(b"\n\n\"hello world\"")]
    #[case(b" ; \"hello world\"")]
    #[case(b" # good morning\n \"hello world\"")]
    #[case(b" # good morning\r\n \"hello world\"")]
    fn test_whitespace_quoted_scalar(#[case] input: &[u8]) {
        let mut reader = TokenReader::new(input);
        assert_eq!(
            reader.read().unwrap(),
            Token::Quoted(Scalar::new(b"hello world"))
        );
        assert!(reader.read().is_err());
    }

    #[rstest]
    #[case(b" a=b ", &[
        Token::Unquoted(Scalar::new(b"a")),
        Token::Operator(Operator::Equal),
        Token::Unquoted(Scalar::new(b"b")),
    ])]
    #[case(b" open={1 2}", &[
        Token::Unquoted(Scalar::new(b"open")),
        Token::Operator(Operator::Equal),
        Token::Open,
        Token::Unquoted(Scalar::new(b"1")),
        Token::Unquoted(Scalar::new(b"2")),
        Token::Close,
    ])]
    #[case(b"field1=-100.535 ", &[
        Token::Unquoted(Scalar::new(b"field1")),
        Token::Operator(Operator::Equal),
        Token::Unquoted(Scalar::new(b"-100.535")),
    ])]
    #[case(b"field1=-100.535", &[
        Token::Unquoted(Scalar::new(b"field1")),
        Token::Operator(Operator::Equal),
        Token::Unquoted(Scalar::new(b"-100.535")),
    ])]
    #[case(b"dlc_enabled={\n\t\"Cop\"\n\t\"WoN\"\n\t\"RP\"\n\t\"AoW\"\n\t\"ED\"\n}", &[
        Token::Unquoted(Scalar::new(b"dlc_enabled")),
        Token::Operator(Operator::Equal),
        Token::Open,
        Token::Quoted(Scalar::new(b"Cop")),
        Token::Quoted(Scalar::new(b"WoN")),
        Token::Quoted(Scalar::new(b"RP")),
        Token::Quoted(Scalar::new(b"AoW")),
        Token::Quoted(Scalar::new(b"ED")),
        Token::Close,
    ])]
    #[case(br#""foo"="bar" "3"="1444.11.11""#, &[
        Token::Quoted(Scalar::new(b"foo")),
        Token::Operator(Operator::Equal),
        Token::Quoted(Scalar::new(b"bar")),
        Token::Quoted(Scalar::new(b"3")),
        Token::Operator(Operator::Equal),
        Token::Quoted(Scalar::new(b"1444.11.11")),
    ])]
    #[case(br#""foo"="bar"3="1444.11.11""#, &[
        Token::Quoted(Scalar::new(b"foo")),
        Token::Operator(Operator::Equal),
        Token::Quoted(Scalar::new(b"bar")),
        Token::Unquoted(Scalar::new(b"3")),
        Token::Operator(Operator::Equal),
        Token::Quoted(Scalar::new(b"1444.11.11")),
    ])]
    #[case(br#"custom_name="THE !@#$%^&*( '\"LEGION\"')""#, &[
        Token::Unquoted(Scalar::new(b"custom_name")),
        Token::Operator(Operator::Equal),
        Token::Quoted(Scalar::new(br#"THE !@#$%^&*( '\"LEGION\"')"#)),
    ])]
    // Preventative measures to ensure we don't regress on imperator color codes
    #[case(b"custom_name=\"ab \x15D ( ID: 691 )\x15!\"", &[
        Token::Unquoted(Scalar::new(b"custom_name")),
        Token::Operator(Operator::Equal),
        Token::Quoted(Scalar::new(b"ab \x15D ( ID: 691 )\x15!")),
    ])]
    // test_no_equal_object_event
    #[case(b"foo{bar=qux}", &[
        Token::Unquoted(Scalar::new(b"foo")),
        Token::Open,
        Token::Unquoted(Scalar::new(b"bar")),
        Token::Operator(Operator::Equal),
        Token::Unquoted(Scalar::new(b"qux")),
        Token::Close,
    ])]
    // test_array_of_objects
    #[case(b"stats={{id=0 type=general} {id=1 type=admiral}}", &[
        Token::Unquoted(Scalar::new(b"stats")),
        Token::Operator(Operator::Equal),
        Token::Open,
        Token::Open,
        Token::Unquoted(Scalar::new(b"id")),
        Token::Operator(Operator::Equal),
        Token::Unquoted(Scalar::new(b"0")),
        Token::Unquoted(Scalar::new(b"type")),
        Token::Operator(Operator::Equal),
        Token::Unquoted(Scalar::new(b"general")),
        Token::Close,
        Token::Open,
        Token::Unquoted(Scalar::new(b"id")),
        Token::Operator(Operator::Equal),
        Token::Unquoted(Scalar::new(b"1")),
        Token::Unquoted(Scalar::new(b"type")),
        Token::Operator(Operator::Equal),
        Token::Unquoted(Scalar::new(b"admiral")),
        Token::Close,
        Token::Close,
    ])]
    // test_no_ws_comment
    #[case(b"foo=abc#def\nbar=qux", &[
        Token::Unquoted(Scalar::new(b"foo")),
        Token::Operator(Operator::Equal),
        Token::Unquoted(Scalar::new(b"abc")),
        Token::Unquoted(Scalar::new(b"bar")),
        Token::Operator(Operator::Equal),
        Token::Unquoted(Scalar::new(b"qux")),
    ])]
    // test_bom
    #[case(b"\xef\xbb\xbf#hello", &[])]
    // test_period_in_identifiers
    #[case(b"flavor_tur.8=yes", &[
        Token::Unquoted(Scalar::new(b"flavor_tur.8")),
        Token::Operator(Operator::Equal),
        Token::Unquoted(Scalar::new(b"yes")),
    ])]
    // test_dashed_identifiers From stellaris saves
    #[case(b"dashed-identifier=yes", &[
        Token::Unquoted(Scalar::new(b"dashed-identifier")),
        Token::Operator(Operator::Equal),
        Token::Unquoted(Scalar::new(b"yes")),
    ])]
    // test_colon_values
    #[case(b"province_id = event_target:agenda_province", &[
        Token::Unquoted(Scalar::new(b"province_id")),
        Token::Operator(Operator::Equal),
        Token::Unquoted(Scalar::new(b"event_target:agenda_province")),
    ])]
    // test_parameter_syntax_with_values
    // the new syntax to pass parameters to script values is explained in
    // stellaris: common/script_values/00_script_values.txt
    #[case(b"mult = value:job_weights_research_modifier|JOB|head_researcher|", &[
        Token::Unquoted(Scalar::new(b"mult")),
        Token::Operator(Operator::Equal),
        Token::Unquoted(Scalar::new(
            b"value:job_weights_research_modifier|JOB|head_researcher|"
        )),
    ])]
    // test_variables
    #[case(b"@planet_standard_scale = 11", &[
        Token::Unquoted(Scalar::new(b"@planet_standard_scale")),
        Token::Operator(Operator::Equal),
        Token::Unquoted(Scalar::new(b"11")),
    ])]
    // test_variables_value
    #[case(b"window_name = @default_window_name", &[
        Token::Unquoted(Scalar::new(b"window_name")),
        Token::Operator(Operator::Equal),
        Token::Unquoted(Scalar::new(b"@default_window_name")),
    ])]
    // test_interpolated_variable
    #[case(b"position = { @[1-leopard_x] @leopard_y }", &[
        Token::Unquoted(Scalar::new(b"position")),
        Token::Operator(Operator::Equal),
        Token::Open,
        Token::Unquoted(Scalar::new(b"@[1-leopard_x]")),
        Token::Unquoted(Scalar::new(b"@leopard_y")),
        Token::Close,
    ])]
    // test_unquoted_non_ascii More vic2 shenanigans
    #[case(b"jean_jaur\xe8s = bar ", &[
        Token::Unquoted(Scalar::new(b"jean_jaur\xe8s")),
        Token::Operator(Operator::Equal),
        Token::Unquoted(Scalar::new(b"bar")),
    ])]
    // test_skip_semicolon
    #[case(b"value=\"win\"; a=b", &[
        Token::Unquoted(Scalar::new(b"value")),
        Token::Operator(Operator::Equal),
        Token::Quoted(Scalar::new(b"win")),
        Token::Unquoted(Scalar::new(b"a")),
        Token::Operator(Operator::Equal),
        Token::Unquoted(Scalar::new(b"b")),
    ])]
    // test_semicolon_as_whitespace
    #[case(b"foo = 0.3;", &[
        Token::Unquoted(Scalar::new(b"foo")),
        Token::Operator(Operator::Equal),
        Token::Unquoted(Scalar::new(b"0.3")),
    ])]
    // test_multiple_semicolons_as_whitespace
    #[case(b"a = 1; b = 2;; c = 3;", &[
        Token::Unquoted(Scalar::new(b"a")),
        Token::Operator(Operator::Equal),
        Token::Unquoted(Scalar::new(b"1")),
        Token::Unquoted(Scalar::new(b"b")),
        Token::Operator(Operator::Equal),
        Token::Unquoted(Scalar::new(b"2")),
        Token::Unquoted(Scalar::new(b"c")),
        Token::Operator(Operator::Equal),
        Token::Unquoted(Scalar::new(b"3")),
    ])]
    // test_consecutive_semicolons
    #[case(b";;;key = value;;;", &[
        Token::Unquoted(Scalar::new(b"key")),
        Token::Operator(Operator::Equal),
        Token::Unquoted(Scalar::new(b"value")),
    ])]
    fn test_input(#[case] input: &[u8], #[case] expected: &[Token]) {
        let mut reader = TokenReader::new(input);
        for (i, e) in expected.iter().enumerate() {
            assert_eq!(*e, reader.read().unwrap(), "failure at token idx: {}", i);
        }

        reader.read().unwrap_err();
        assert_eq!(reader.position(), input.len());

        let mut reader = TokenReader::from_slice(input);
        for (i, e) in expected.iter().enumerate() {
            assert_eq!(*e, reader.read().unwrap(), "failure at token idx: {}", i);
        }

        reader.read().unwrap_err();
        assert_eq!(reader.position(), input.len());
    }

    #[rstest]
    #[case(b"   hello=  butIsaytoYou", &[
        Token::Unquoted(Scalar::new(b"hello")),
        Token::Operator(Operator::Equal),
        Token::Unquoted(Scalar::new(b"butIsaytoYou")),
    ])]
    #[case(b"  \"lovely\"=  \"who is it\"", &[
        Token::Quoted(Scalar::new(b"lovely")),
        Token::Operator(Operator::Equal),
        Token::Quoted(Scalar::new(b"who is it")),
    ])]
    #[case(br#"  "name"=  "\"jolly\" john""#, &[
        Token::Quoted(Scalar::new(b"name")),
        Token::Operator(Operator::Equal),
        Token::Quoted(Scalar::new(br#"\"jolly\" john"#)),
    ])]
    fn test_refill(#[case] input: &[u8], #[case] expected: &[Token]) {
        let min_buffer_size = expected
            .iter()
            .filter_map(|x| match x {
                Token::Unquoted(s) => Some(s.as_bytes().len()),
                Token::Quoted(s) => Some(s.as_bytes().len()),
                _ => None,
            })
            .max()
            .unwrap()
            + 1;

        for i in min_buffer_size..min_buffer_size + 10 {
            let mut reader = TokenReader::from_reader_with_buf(input, vec![0; i]);
            for e in expected.iter() {
                assert_eq!(*e, reader.read().unwrap());
            }

            assert!(reader.read().is_err());
        }
    }

    /// Reads at most `max` bytes at a time.
    struct ShortReads<'a> {
        data: &'a [u8],
        max: usize,
    }

    impl Read for ShortReads<'_> {
        fn read(&mut self, buf: &mut [u8]) -> io::Result<usize> {
            let len = buf.len().min(self.max);
            self.data.read(&mut buf[..len])
        }
    }

    #[test]
    fn test_escape_split_between_reads() {
        let data = br#""a\"b" = c"#;
        let input = ShortReads { data, max: 1 };
        let mut reader = TokenReader::from_reader_with_buf(input, vec![0; 16]);
        for expected in [
            Token::Quoted(Scalar::new(br#"a\"b"#)),
            Token::Operator(Operator::Equal),
            Token::Unquoted(Scalar::new(b"c")),
        ] {
            assert_eq!(reader.read().unwrap(), expected);
        }
        assert_eq!(reader.next().unwrap(), None);
    }

    /// Where the reads and the buffer split the data doesn't change the tokens.
    #[rstest]
    #[case::escapes(br#""a\"b" = "\"\"" "\\\"" = "\\\\" "\"\\" x\"y" "\a\\\\\\\"b" "" end"#)]
    #[case::comments(b"# \"\\\" {\na=\"# \\\\\" # b\n{\"#\\\"\"}#\r\n;c # \"")]
    #[case::operators(b"a=b c==d e<f<=g>h>=i!=j!k?=l?m = \"=\\\"=\" <= \"\\\\\">=n == o")]
    #[case::others(b"\xef\xbb\xbfa={@b @[1 + \"c] d\xe8e\t[f]};g=-1.5\r\n")]
    #[case::unterminated(br#"a="b\"c\\\" d"#)]
    fn test_reader_tokens_match_slice(#[case] data: &[u8]) {
        fn assert_same(mut reader: TokenReader, data: &[u8], at: &str) {
            let mut slice = TokenReader::from_slice(data);
            loop {
                let expected = slice.next().map_err(|e| e.into_kind());
                let actual = reader.next().map_err(|e| e.into_kind());
                assert_eq!(actual, expected, "{at}");
                if matches!(expected, Ok(None) | Err(_)) {
                    break;
                }
            }
        }

        // The smallest buffer holds the longest token of each case.
        let (reads, sizes) = if cfg!(miri) {
            (1..=2, 24..=24)
        } else {
            (1..=data.len(), 24..=data.len() + 1)
        };
        for max in reads {
            for size in sizes.clone() {
                let input = ShortReads { data, max };
                let reader = TokenReader::from_reader_with_buf(input, vec![0; size]);
                assert_same(
                    reader,
                    data,
                    &format!("read size {max}, buffer size {size}"),
                );
            }
        }
    }

    /// The control characters that separate tokens are skipped wherever the
    /// window ends. The eight byte scan of the whitespace takes 0x08 and 0x0b
    /// too.
    #[rstest]
    fn test_control_whitespace(
        #[values(b'\x08', b'\x0b', b'\x0c')] space: u8,
        #[values(0, 1, 8, 40)] padding: usize,
    ) {
        let mut data = vec![b'a', b'=', space, b'b', b' ', b'=', space, space, b'{'];
        data.extend(std::iter::repeat_n(b' ', padding));
        let expected = [
            Token::Unquoted(Scalar::new(b"a")),
            Token::Operator(Operator::Equal),
            Token::Unquoted(Scalar::new(b"b")),
            Token::Operator(Operator::Equal),
            Token::Open,
        ];

        for max in 1..=data.len() {
            let input = ShortReads { data: &data, max };
            for mut reader in [TokenReader::from_slice(&data), TokenReader::new(input)] {
                for token in expected {
                    assert_eq!(reader.read().unwrap(), token);
                }
                assert_eq!(reader.next().unwrap(), None);
            }
        }

        let data = [b'h', b' ', space, b'{', b'1', b'}', b'c'];
        let mut reader = TokenReader::from_slice(&data);
        assert_eq!(reader.read().unwrap(), Token::Unquoted(Scalar::new(b"h")));
        reader.skip_unquoted_value().unwrap();
        assert_eq!(reader.read().unwrap(), Token::Unquoted(Scalar::new(b"c")));
    }

    fn collect(mut reader: TokenReader) -> Result<Vec<String>, ReaderErrorKind> {
        let mut tokens = Vec::new();
        while let Some(token) = reader.next().map_err(|e| e.into_kind())? {
            tokens.push(match token {
                Token::Unquoted(s) => format!("{:x?}", s.as_bytes()),
                token => format!("{token:?}"),
            });
        }
        Ok(tokens)
    }

    /// The first byte of a BOM is a letter in Windows-1252, so only a whole BOM
    /// at the start of the data isn't text.
    #[rstest]
    #[case::end(b"a=\xef", b"a = \xef")]
    #[case::near_end(b"a=\xefb", b"a = \xefb")]
    #[case::close(b"a={\xef}", b"a = { \xef }")]
    #[case::middle(b"a=\xef\xbb\xbfb", b"a = \xef\xbb\xbfb")]
    #[case::after_space(b" \xef\xbb\xbf = 1", b"\xef\xbb\xbf = 1")]
    #[case::only_first(b"\xef", b"\xef")]
    #[case::only_two(b"\xef\xbb", b"\xef\xbb")]
    #[case::first_word(b"\xef\xbba = 1", b"\xef\xbba = 1")]
    #[case::only_bom(b"\xef\xbb\xbf", b"")]
    #[case::bom(b"\xef\xbb\xbfa=1", b"a = 1")]
    #[case::two_boms(b"\xef\xbb\xbf\xef\xbb\xbf", b"\xef\xbb\xbf")]
    fn test_bom_bytes(#[case] data: &[u8], #[case] expected: &[u8]) {
        let expected: Vec<String> = expected
            .split(|x| *x == b' ')
            .filter(|x| !x.is_empty())
            .map(|x| match x {
                b"=" => format!("{:?}", Token::Operator(Operator::Equal)),
                b"{" => format!("{:?}", Token::Open),
                b"}" => format!("{:?}", Token::Close),
                x => format!("{x:x?}"),
            })
            .collect();
        let mut padded = data.to_vec();
        padded.extend([b' '; 16]);
        for data in [data, &padded] {
            assert_eq!(collect(TokenReader::from_slice(data)), Ok(expected.clone()));
            for max in 1..=data.len() {
                let reader = TokenReader::new(ShortReads { data, max });
                assert_eq!(collect(reader), Ok(expected.clone()), "read size {max}");
            }
        }
    }

    /// A token that arrives in many reads must not use stack for each of them.
    /// Debug builds don't turn a tail call into a loop.
    #[rstest]
    #[case::quoted(b"\"", b"\"")]
    #[case::unquoted(b"", b"")]
    #[case::variable(b"@", b"")]
    #[case::calculation(b"@[", b"]")]
    #[case::comment(b"#", b"\n a")]
    #[case::whitespace(b"   ", b"")]
    fn test_long_token_in_short_reads(#[case] open: &[u8], #[case] close: &[u8]) {
        let len = if cfg!(miri) { 50 } else { 20_000 };
        let data = [open, &vec![b'x'; len], close].concat();
        let reader = TokenReader::new(ShortReads {
            data: &data,
            max: 1,
        });
        assert_eq!(collect(reader).unwrap().len(), 1);

        let data = vec![b' '; len];
        let reader = TokenReader::new(ShortReads {
            data: &data,
            max: 1,
        });
        assert_eq!(collect(reader).unwrap().len(), 0);
    }

    /// The position after a token doesn't depend on how the data arrives.
    #[test]
    fn test_position_in_short_reads() {
        let data = b"abc d ef _g @h @[i] \xe8 j\tk=l{m }\"n\" o";
        let positions = |mut reader: TokenReader| {
            let mut positions = Vec::new();
            while reader.next().unwrap().is_some() {
                positions.push(reader.position());
            }
            positions
        };

        let expected = positions(TokenReader::from_slice(data));
        assert_eq!(expected[..3], [4, 6, 9]);
        for max in 1..=data.len() {
            let reader = TokenReader::from_reader_with_buf(ShortReads { data, max }, vec![0; 8]);
            assert_eq!(positions(reader), expected, "read size {max}");
        }
    }

    #[rstest]
    #[case(b"a=b c=d } done")]
    #[case(br#"a=alongervalue c=d } done"#)]
    #[case(br#"a="a long quoted value" c=d } done"#)]
    #[case(br#"a="a long \"quoted value\" with escapes" c=d } done"#)]
    #[case(br#"a={"an object" { "nested array" }} c=d } done"#)]
    fn test_skip_container(#[case] input: &[u8]) {
        for i in 8..16 {
            let mut reader = TokenReader::from_reader_with_buf(input, vec![0; i]);
            reader.skip_container().unwrap();

            assert_eq!(
                reader.read().unwrap(),
                Token::Unquoted(Scalar::new(b"done"))
            );
        }
    }

    /// Wherever the data is cut, a stream gives the tokens and skips of a
    /// slice. Miri sees a read past the end of either.
    #[test]
    fn test_cut_data() {
        let data =
            b"a={ b=\"cccccccccccccccc\" #d\n==e }\n\t\t\t\t\t\t\t={ffffffffffffffff \"g\\\"h\\\\\" } ";
        for cut in 0..=data.len() {
            let data: Box<[u8]> = data[..cut].into();
            let readers = || {
                let stream = TokenReader::from_reader_with_buf(&data[..], vec![0; 24]);
                (TokenReader::from_slice(&data), stream)
            };

            let (mut slice, mut stream) = readers();
            loop {
                let token = slice.next().map_err(|e| e.kind());
                assert_eq!(token, stream.next().map_err(|e| e.kind()), "{cut}");
                if !matches!(token, Ok(Some(_))) {
                    break;
                }
            }

            let (mut slice, mut stream) = readers();
            while let Ok(Some(Token::Unquoted(_) | Token::Operator(_))) = slice.next() {
                stream.next().unwrap();
                let skipped = slice.skip_unquoted_value().map_err(|e| e.kind());
                assert_eq!(
                    skipped,
                    stream.skip_unquoted_value().map_err(|e| e.kind()),
                    "{cut}"
                );
                assert_eq!(slice.position(), stream.position(), "{cut}");
            }
        }
    }

    #[rstest]
    #[case(b"\"\\")]
    fn test_crash_regression(#[case] input: &[u8]) {
        let mut reader = TokenReader::new(input);
        while let Ok(Some(_)) = reader.next() {}
    }
}
