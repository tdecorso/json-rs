use std::fmt::{Display, Formatter, Write};

#[derive(Debug, Clone, PartialEq)]
pub enum Value {
    Null,
    Boolean(bool),
    Number(f64),
    String(String),
    Array(Vec<Value>),
    Object(Vec<(String, Value)>),
}

#[derive(Debug, PartialEq, Eq)]
pub enum ParseError {
    UnexpectedEnd,
    InvalidHexSequence,
    InvalidString,
    InvalidEscape,
    TrailingGarbage,
    InvalidNumber,
    InvalidLiteral,
    DepthLimitExceeded,
    InvalidArray,
    InvalidObject,
}

const JSON_MAX_DEPTH: usize = 200;

struct Parser<'a> {
    input: &'a str,
    pos: usize,
    line: usize,
    col: usize,
}

#[derive(Debug, PartialEq)]
pub enum SerializeError {
    NonFiniteNumber,
}

fn is_unescaped(c: char) -> bool {
    (c >= 0x20 as char && c <= 0x21 as char)
        || (c >= 0x23 as char && c <= 0x5B as char)
        || (c >= 0x5D as char && c <= '\u{10FFFF}')
}

fn simple_escape(c: char) -> Option<char> {
    match c {
        '"' => Some('"'),
        '\\' => Some('\\'),
        '/' => Some('/'),
        'b' => Some('\u{0008}'),
        'f' => Some('\u{000C}'),
        'n' => Some('\n'),
        'r' => Some('\r'),
        't' => Some('\t'),
        _ => None,
    }
}

fn hex_value(c: char) -> Option<u16> {
    c.to_digit(16).map(|value| value as u16)
}

fn is_digit1_9(c: char) -> bool {
    ('1'..='9').contains(&c)
}

fn push_indent(out: &mut String, indent: usize) {
    for _ in 0..indent * 2 {
        out.push(' ');
    }
}

fn write_string(out: &mut String, s: &str) {
    out.push('"');
    for c in s.chars() {
        match c {
            '"' => out.push_str("\\\""),
            '\\' => out.push_str("\\\\"),
            '\u{08}' => out.push_str("\\b"),
            '\u{0C}' => out.push_str("\\f"),
            '\n' => out.push_str("\\n"),
            '\r' => out.push_str("\\r"),
            '\t' => out.push_str("\\t"),
            c if (c as u32) < 0x20 => {
                let code = c as u32;
                write!(out, "\\u{code:04X}").unwrap();
            }
            c => out.push(c),
        }
    }
    out.push('"');
}

fn write_value(
    out: &mut String,
    value: &Value,
    pretty: bool,
    indent: usize,
) -> Result<(), SerializeError> {
    match value {
        Value::Null => out.push_str("null"),
        Value::Boolean(b) => out.push_str(if *b { "true" } else { "false" }),
        Value::Number(n) => {
            if !n.is_finite() {
                return Err(SerializeError::NonFiniteNumber);
            }
            write!(out, "{n}").unwrap();
        }
        Value::String(s) => write_string(out, s),
        Value::Array(items) => {
            out.push('[');
            for (i, item) in items.iter().enumerate() {
                if i > 0 {
                    out.push(',');
                }
                if pretty {
                    out.push('\n');
                    push_indent(out, indent + 1);
                }
                write_value(out, item, pretty, indent + 1)?;
            }
            if pretty && !items.is_empty() {
                out.push('\n');
                push_indent(out, indent);
            }
            out.push(']');
        }
        Value::Object(members) => {
            out.push('{');
            for (i, (key, val)) in members.iter().enumerate() {
                if i > 0 {
                    out.push(',');
                }
                if pretty {
                    out.push('\n');
                    push_indent(out, indent + 1);
                }
                write_string(out, key);
                out.push_str(if pretty { ": " } else { ":" });
                write_value(out, val, pretty, indent + 1)?;
            }
            if pretty && !members.is_empty() {
                out.push('\n');
                push_indent(out, indent);
            }
            out.push('}');
        }
    }
    Ok(())
}

impl Value {
    pub fn serialize(&self, pretty: bool) -> Result<String, SerializeError> {
        let mut out = String::new();
        write_value(&mut out, self, pretty, 0)?;
        Ok(out)
    }
}

impl Display for Value {
    fn fmt(&self, f: &mut Formatter) -> Result<(), std::fmt::Error> {
        let out = self.serialize(true).map_err(|_| std::fmt::Error)?;
        write!(f, "{out}")
    }
}

impl Parser<'_> {
    fn at_end(&self) -> bool {
        self.pos >= self.input.len()
    }

    fn peek(&self) -> Option<char> {
        self.input.get(self.pos..)?.chars().next()
    }

    fn advance(&mut self) -> Result<(), ParseError> {
        let ch = self.peek().ok_or(ParseError::UnexpectedEnd)?;
        self.pos += ch.len_utf8();

        if ch == '\n' {
            self.line += 1;
            self.col = 1;
        } else {
            self.col += 1;
        }
        Ok(())
    }

    fn skip_ws(&mut self) -> Result<(), ParseError> {
        while matches!(self.peek(), Some(' ' | '\t' | '\n' | '\r')) {
            self.advance()?;
        }
        Ok(())
    }

    fn consume_hex(&mut self) -> Result<u16, ParseError> {
        let mut out: u16 = 0;
        for _ in 0..4 {
            let c = self.peek().ok_or(ParseError::UnexpectedEnd)?;
            let v = hex_value(c).ok_or(ParseError::InvalidHexSequence)?;
            self.advance()?;
            out = (out << 4) | v;
        }
        Ok(out)
    }

    fn consume_unicode_escape(&mut self) -> Result<char, ParseError> {
        self.advance()?;
        let hi = self.consume_hex()?;
        let cp = if (0xD800..=0xDBFF).contains(&hi) {
            if self.peek() != Some('\\') {
                return Err(ParseError::InvalidHexSequence);
            }
            self.advance()?;
            if self.peek() != Some('u') {
                return Err(ParseError::InvalidHexSequence);
            }
            self.advance()?;
            let lo = self.consume_hex()?;
            if !(0xDC00..=0xDFFF).contains(&lo) {
                return Err(ParseError::InvalidHexSequence);
            }
            0x10000u32 + ((hi as u32 - 0xD800) << 10) + (lo as u32 - 0xDC00)
        } else if (0xDC00..=0xDFFF).contains(&hi) {
            return Err(ParseError::InvalidHexSequence);
        } else {
            hi as u32
        };
        char::from_u32(cp).ok_or(ParseError::InvalidHexSequence)
    }

    fn consume_string(&mut self) -> Result<String, ParseError> {
        self.advance()?;
        let mut s = String::new();
        loop {
            match self.peek() {
                Some('"') => {
                    self.advance()?;
                    break;
                }
                Some(c) if is_unescaped(c) => {
                    self.advance()?;
                    s.push(c);
                    continue;
                }
                Some('\\') => {
                    self.advance()?;
                    let e = self.peek().ok_or(ParseError::UnexpectedEnd)?;
                    if let Some(decoded) = simple_escape(e) {
                        self.advance()?;
                        s.push(decoded);
                    } else if e == 'u' {
                        let ch = self.consume_unicode_escape()?;
                        s.push(ch);
                    } else {
                        return Err(ParseError::InvalidEscape);
                    }
                    continue;
                }
                None => return Err(ParseError::UnexpectedEnd),
                Some(_) => return Err(ParseError::InvalidString),
            }
        }
        Ok(s)
    }

    fn consume_number(&mut self) -> Result<f64, ParseError> {
        let start = self.pos;

        if self.peek() == Some('-') {
            self.advance()?;
        }

        match self.peek() {
            Some('0') => self.advance()?,
            Some(c) if is_digit1_9(c) => {
                self.advance()?;
                while matches!(self.peek(), Some(c) if c.is_ascii_digit()) {
                    self.advance()?;
                }
            }
            _ => return Err(ParseError::InvalidNumber),
        }

        if self.peek() == Some('.') {
            self.advance()?;
            if !matches!(self.peek(), Some(c) if c.is_ascii_digit()) {
                return Err(ParseError::InvalidNumber);
            }
            while matches!(self.peek(), Some(c) if c.is_ascii_digit()) {
                self.advance()?;
            }
        }

        if matches!(self.peek(), Some('e' | 'E')) {
            self.advance()?;
            if matches!(self.peek(), Some('+' | '-')) {
                self.advance()?;
            }
            if !matches!(self.peek(), Some(c) if c.is_ascii_digit()) {
                return Err(ParseError::InvalidNumber);
            }
            while matches!(self.peek(), Some(c) if c.is_ascii_digit()) {
                self.advance()?;
            }
        }

        self.input[start..self.pos]
            .parse::<f64>()
            .map_err(|_| ParseError::InvalidNumber)
    }

    fn consume_literal(&mut self, word: &str) -> Result<(), ParseError> {
        for expected in word.chars() {
            if self.peek() != Some(expected) {
                return Err(ParseError::InvalidLiteral);
            }
            self.advance()?;
        }
        Ok(())
    }

    fn consume_array(&mut self, depth: usize) -> Result<Value, ParseError> {
        if depth >= JSON_MAX_DEPTH {
            return Err(ParseError::DepthLimitExceeded);
        }
        self.advance()?;
        let mut items = Vec::new();
        self.skip_ws()?;

        if self.peek() == Some(']') {
            self.advance()?;
            return Ok(Value::Array(items));
        }

        loop {
            let value = self.consume_value(depth + 1)?;
            items.push(value);
            self.skip_ws()?;
            match self.peek() {
                Some(']') => {
                    self.advance()?;
                    return Ok(Value::Array(items));
                }
                Some(',') => {
                    self.advance()?;
                    self.skip_ws()?;
                }
                _ => return Err(ParseError::InvalidArray),
            }
        }
    }

    fn consume_object(&mut self, depth: usize) -> Result<Value, ParseError> {
        if depth >= JSON_MAX_DEPTH {
            return Err(ParseError::DepthLimitExceeded);
        }
        self.advance()?;
        let mut members = Vec::new();
        self.skip_ws()?;

        if self.peek() == Some('}') {
            self.advance()?;
            return Ok(Value::Object(members));
        }

        loop {
            self.skip_ws()?;
            if self.peek() != Some('"') {
                return Err(ParseError::InvalidObject);
            }
            let key = self.consume_string()?;

            self.skip_ws()?;
            if self.peek() != Some(':') {
                return Err(ParseError::InvalidObject);
            }
            self.advance()?;
            self.skip_ws()?;

            let value = self.consume_value(depth + 1)?;
            members.push((key, value));

            self.skip_ws()?;
            match self.peek() {
                Some('}') => {
                    self.advance()?;
                    return Ok(Value::Object(members));
                }
                Some(',') => {
                    self.advance()?;
                    self.skip_ws()?;
                }
                _ => return Err(ParseError::InvalidObject),
            }
        }
    }

    fn consume_value(&mut self, depth: usize) -> Result<Value, ParseError> {
        match self.peek() {
            Some('"') => Ok(Value::String(self.consume_string()?)),
            Some('-') => Ok(Value::Number(self.consume_number()?)),
            Some(c) if c.is_ascii_digit() => Ok(Value::Number(self.consume_number()?)),
            Some('t') => {
                self.consume_literal("true")?;
                Ok(Value::Boolean(true))
            }
            Some('f') => {
                self.consume_literal("false")?;
                Ok(Value::Boolean(false))
            }
            Some('n') => {
                self.consume_literal("null")?;
                Ok(Value::Null)
            }
            Some('[') => self.consume_array(depth),
            Some('{') => self.consume_object(depth),
            _ => Err(ParseError::UnexpectedEnd),
        }
    }
}

pub fn parse(buffer: &str) -> Result<Value, ParseError> {
    let mut parser = Parser {
        input: buffer,
        pos: 0,
        line: 1,
        col: 0,
    };

    parser.skip_ws()?;
    let result = parser.consume_value(0)?;
    parser.skip_ws()?;
    if !parser.at_end() {
        return Err(ParseError::TrailingGarbage);
    }
    Ok(result)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn empty_string() {
        assert_eq!(parse(r#""""#), Ok(Value::String(String::new())));
    }
    #[test]
    fn simple_escapes() {
        assert_eq!(
            parse(r#""a\n\t\\\"""#),
            Ok(Value::String("a\n\t\\\"".to_string()))
        );
    }
    #[test]
    fn unicode_basic() {
        assert_eq!(parse(r#""\u0041""#), Ok(Value::String("A".to_string())));
    }
    #[test]
    fn unicode_e_acute() {
        assert_eq!(parse(r#""\u00E9""#), Ok(Value::String("é".to_string())));
    }
    #[test]
    fn surrogate_pair() {
        assert_eq!(
            parse(r#""\uD83D\uDE00""#),
            Ok(Value::String("😀".to_string()))
        );
    }
    #[test]
    fn lone_low_surrogate() {
        assert!(parse(r#""\uDC00""#).is_err());
    }
    #[test]
    fn lone_high_surrogate() {
        assert!(parse(r#""\uD800x""#).is_err());
    }
    #[test]
    fn raw_multibyte() {
        assert_eq!(parse("\"héllo\""), Ok(Value::String("héllo".to_string())));
    }
    #[test]
    fn trailing_garbage() {
        assert!(parse("\"hi\" x").is_err());
    }
    #[test]
    fn simple_number() {
        assert_eq!(parse("5"), Ok(Value::Number(5.0)));
    }
    #[test]
    fn negative() {
        assert_eq!(parse("-0.5"), Ok(Value::Number(-0.5)));
    }
    #[test]
    fn exponent() {
        assert_eq!(parse("1e3"), Ok(Value::Number(1000.0)));
    }
    #[test]
    fn bad_number() {
        assert!(parse("1.").is_err());
        assert!(parse("01x").is_err());
    }
    #[test]
    fn empty_input() {
        assert!(parse("").is_err());
    }
    #[test]
    fn null_literal() {
        assert_eq!(parse("null"), Ok(Value::Null));
    }
    #[test]
    fn bool_literals() {
        assert_eq!(parse("true"), Ok(Value::Boolean(true)));
        assert_eq!(parse("false"), Ok(Value::Boolean(false)));
    }
    #[test]
    fn bad_literals() {
        assert!(parse("tru").is_err());
        assert!(parse("truex").is_err());
        assert!(parse("nul").is_err());
    }

    #[test]
    fn empty_array() {
        assert_eq!(parse("[]"), Ok(Value::Array(vec![])));
    }
    #[test]
    fn flat_array() {
        assert_eq!(
            parse("[1, 2, 3]"),
            Ok(Value::Array(vec![
                Value::Number(1.0),
                Value::Number(2.0),
                Value::Number(3.0),
            ]))
        );
    }
    #[test]
    fn mixed_array() {
        assert_eq!(
            parse(r#"[1, "two", true, null]"#),
            Ok(Value::Array(vec![
                Value::Number(1.0),
                Value::String("two".to_string()),
                Value::Boolean(true),
                Value::Null,
            ]))
        );
    }
    #[test]
    fn nested_array() {
        assert_eq!(
            parse("[[1], [2, 3]]"),
            Ok(Value::Array(vec![
                Value::Array(vec![Value::Number(1.0)]),
                Value::Array(vec![Value::Number(2.0), Value::Number(3.0)]),
            ]))
        );
    }
    #[test]
    fn array_errors() {
        assert!(parse("[1,]").is_err()); // trailing comma
        assert!(parse("[1, 2").is_err()); // unclosed
        assert!(parse("[1 2]").is_err()); // missing comma
    }
    #[test]
    fn depth_limit() {
        let deep = format!("{}{}", "[".repeat(201), "]".repeat(201));
        assert!(parse(&deep).is_err());
    }
    #[test]
    fn empty_object() {
        assert_eq!(parse("{}"), Ok(Value::Object(vec![])));
    }
    #[test]
    fn simple_object() {
        assert_eq!(
            parse(r#"{"a": 1, "b": true}"#),
            Ok(Value::Object(vec![
                ("a".to_string(), Value::Number(1.0)),
                ("b".to_string(), Value::Boolean(true)),
            ]))
        );
    }
    #[test]
    fn nested_object() {
        assert_eq!(
            parse(r#"{"a": {"b": [1, 2]}}"#),
            Ok(Value::Object(vec![(
                "a".to_string(),
                Value::Object(vec![(
                    "b".to_string(),
                    Value::Array(vec![Value::Number(1.0), Value::Number(2.0)]),
                )]),
            )]))
        );
    }
    #[test]
    fn object_errors() {
        assert!(parse(r#"{"a" 1}"#).is_err()); // missing colon
        assert!(parse(r#"{"a": 1,}"#).is_err()); // trailing comma
        assert!(parse(r#"{1: 2}"#).is_err()); // non-string key
        assert!(parse(r#"{"a": 1"#).is_err()); // unclosed
    }
    #[test]
    fn duplicate_keys() {
        assert_eq!(
            parse(r#"{"a": 1, "a": 2}"#),
            Ok(Value::Object(vec![
                ("a".to_string(), Value::Number(1.0)),
                ("a".to_string(), Value::Number(2.0)),
            ]))
        );
    }

    #[test]
    fn serialize_compact() {
        let v = parse(" [1, 2] ").unwrap();
        assert_eq!(v.serialize(false).unwrap(), "[1,2]");
    }

    #[test]
    fn serialize_pretty() {
        let v = parse(r#"{"a":1,"b":[true,null]}"#).unwrap();
        assert_eq!(
            v.serialize(true).unwrap(),
            "{\n  \"a\": 1,\n  \"b\": [\n    true,\n    null\n  ]\n}"
        );
    }

    #[test]
    fn serialize_escapes() {
        let v = Value::String("a\nb\t\"c\\".to_string());
        assert_eq!(v.serialize(false).unwrap(), "\"a\\nb\\t\\\"c\\\\\"");
    }

    #[test]
    fn serialize_control_char() {
        assert_eq!(
            Value::String("\u{1}".to_string()).serialize(false).unwrap(),
            "\"\\u0001\""
        );
    }

    #[test]
    fn serialize_non_ascii_raw() {
        let v = Value::String("é😀".to_string());
        assert_eq!(v.serialize(false).unwrap(), "\"é😀\"");
    }

    #[test]
    fn serialize_non_finite_errors() {
        assert_eq!(
            Value::Number(f64::NAN).serialize(false),
            Err(SerializeError::NonFiniteNumber)
        );
    }

    fn roundtrip(input: &str) {
        let v = parse(input).unwrap();
        let text = v.serialize(false).unwrap();
        assert_eq!(parse(&text).unwrap(), v);
    }

    #[test]
    fn roundtrip_values() {
        roundtrip(r#"{"a":[1,-2.5,1e3],"b":"x\ny","c":[true,false,null]}"#);
        roundtrip(r#"[[],[{}],{"k":{"n":[0,-0.0]}}]"#);
    }
}
