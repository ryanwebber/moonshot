//! A reader for the report's JSON, so tests check `moonshot report --json` as a tool would read
//! it: `json::parse(&report.json())?["erasable"]["by_root"][0]["workspaces"].as_u64()`.
//!
//! It reads what [`Report::json`](super::Report::json) writes, which is plain JSON: objects,
//! arrays, strings with the escapes [`string`](super::string) makes, numbers, `true`, `false`
//! and `null`. A number with a fraction is kept as its text: the report writes values exactly
//! (`-3071.999988555908203125`), more digits than an `f64` holds. Keys keep their order. Indexing a key or an element that isn't there gives
//! [`Value::Null`], as a missing field reads in most JSON tools.

use std::ops::Index;

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Value {
    Null,
    Bool(bool),
    Int(i64),
    /// A number with a fraction or an exponent, as written.
    Decimal(String),
    String(String),
    Array(Vec<Value>),
    Object(Vec<(String, Value)>),
}

static NULL: Value = Value::Null;

impl Value {
    #[must_use]
    pub fn as_u64(&self) -> Option<u64> {
        match self {
            Value::Int(n) => u64::try_from(*n).ok(),
            _ => None,
        }
    }

    #[must_use]
    pub fn as_i64(&self) -> Option<i64> {
        match self {
            Value::Int(n) => Some(*n),
            _ => None,
        }
    }

    /// A number's text, integer or not, exactly as the report wrote it.
    #[must_use]
    pub fn as_number(&self) -> Option<String> {
        match self {
            Value::Int(n) => Some(n.to_string()),
            Value::Decimal(text) => Some(text.clone()),
            _ => None,
        }
    }

    #[must_use]
    pub fn as_str(&self) -> Option<&str> {
        match self {
            Value::String(s) => Some(s),
            _ => None,
        }
    }

    #[must_use]
    pub fn as_array(&self) -> Option<&[Value]> {
        match self {
            Value::Array(items) => Some(items),
            _ => None,
        }
    }

    /// An array's elements, or none for anything else.
    pub fn iter(&self) -> std::slice::Iter<'_, Value> {
        self.as_array().unwrap_or(&[]).iter()
    }

    /// An object's keys, in order.
    #[must_use]
    pub fn keys(&self) -> Vec<&str> {
        match self {
            Value::Object(fields) => fields.iter().map(|(k, _)| k.as_str()).collect(),
            _ => Vec::new(),
        }
    }
}

impl Index<&str> for Value {
    type Output = Value;

    fn index(&self, key: &str) -> &Value {
        match self {
            Value::Object(fields) => fields.iter().find(|(k, _)| k == key).map_or(&NULL, |(_, v)| v),
            _ => &NULL,
        }
    }
}

impl Index<usize> for Value {
    type Output = Value;

    fn index(&self, i: usize) -> &Value {
        self.as_array().and_then(|items| items.get(i)).unwrap_or(&NULL)
    }
}

/// `text` as one JSON value.
///
/// # Errors
///
/// Where it stops being JSON this reader takes: the byte offset and what was there.
pub fn parse(text: &str) -> Result<Value, String> {
    let mut p = Parser {
        text: text.as_bytes(),
        at: 0,
    };
    let value = p.value()?;
    p.space();
    if p.at != p.text.len() {
        return p.fail("more after the value");
    }
    Ok(value)
}

struct Parser<'t> {
    text: &'t [u8],
    at: usize,
}

impl Parser<'_> {
    fn fail<T>(&self, what: &str) -> Result<T, String> {
        Err(format!("byte {}: {what}", self.at))
    }

    fn space(&mut self) {
        while self.text.get(self.at).is_some_and(u8::is_ascii_whitespace) {
            self.at += 1;
        }
    }

    fn peek(&mut self) -> Option<u8> {
        self.space();
        self.text.get(self.at).copied()
    }

    fn expect(&mut self, byte: u8) -> Result<(), String> {
        if self.peek() == Some(byte) {
            self.at += 1;
            Ok(())
        } else {
            self.fail(&format!("expected `{}`", byte as char))
        }
    }

    fn word(&mut self, word: &str, value: Value) -> Result<Value, String> {
        if self.text[self.at..].starts_with(word.as_bytes()) {
            self.at += word.len();
            Ok(value)
        } else {
            self.fail("not a value")
        }
    }

    fn value(&mut self) -> Result<Value, String> {
        match self.peek() {
            Some(b'{') => self.object(),
            Some(b'[') => self.array(),
            Some(b'"') => Ok(Value::String(self.string()?)),
            Some(b't') => self.word("true", Value::Bool(true)),
            Some(b'f') => self.word("false", Value::Bool(false)),
            Some(b'n') => self.word("null", Value::Null),
            Some(b'-' | b'0'..=b'9') => self.number(),
            _ => self.fail("not a value"),
        }
    }

    fn object(&mut self) -> Result<Value, String> {
        self.expect(b'{')?;
        let mut fields = Vec::new();
        if self.peek() == Some(b'}') {
            self.at += 1;
            return Ok(Value::Object(fields));
        }
        loop {
            if self.peek() != Some(b'"') {
                return self.fail("expected a key");
            }
            let key = self.string()?;
            self.expect(b':')?;
            fields.push((key, self.value()?));
            match self.peek() {
                Some(b',') => self.at += 1,
                Some(b'}') => {
                    self.at += 1;
                    return Ok(Value::Object(fields));
                }
                _ => return self.fail("expected `,` or `}`"),
            }
        }
    }

    fn array(&mut self) -> Result<Value, String> {
        self.expect(b'[')?;
        let mut items = Vec::new();
        if self.peek() == Some(b']') {
            self.at += 1;
            return Ok(Value::Array(items));
        }
        loop {
            items.push(self.value()?);
            match self.peek() {
                Some(b',') => self.at += 1,
                Some(b']') => {
                    self.at += 1;
                    return Ok(Value::Array(items));
                }
                _ => return self.fail("expected `,` or `]`"),
            }
        }
    }

    fn string(&mut self) -> Result<String, String> {
        self.expect(b'"')?;
        let mut bytes = Vec::new();
        loop {
            let Some(&byte) = self.text.get(self.at) else {
                return self.fail("the string doesn't end");
            };
            self.at += 1;
            match byte {
                b'"' => break,
                b'\\' => {
                    let Some(&escaped) = self.text.get(self.at) else {
                        return self.fail("the string doesn't end");
                    };
                    self.at += 1;
                    let c = match escaped {
                        b'"' => '"',
                        b'\\' => '\\',
                        b'/' => '/',
                        b'n' => '\n',
                        b't' => '\t',
                        b'r' => '\r',
                        b'u' => {
                            let hex = self.text.get(self.at..self.at + 4).and_then(|h| std::str::from_utf8(h).ok());
                            let Some(c) = hex.and_then(|h| u32::from_str_radix(h, 16).ok()).and_then(char::from_u32) else {
                                return self.fail("a `\\u` escape this reader doesn't take");
                            };
                            self.at += 4;
                            c
                        }
                        _ => return self.fail("an unknown escape"),
                    };
                    let mut buf = [0; 4];
                    bytes.extend_from_slice(c.encode_utf8(&mut buf).as_bytes());
                }
                _ => bytes.push(byte),
            }
        }
        String::from_utf8(bytes).or_else(|_| self.fail("a string that isn't UTF-8"))
    }

    fn digits(&mut self) -> Result<(), String> {
        let start = self.at;
        while self.text.get(self.at).is_some_and(u8::is_ascii_digit) {
            self.at += 1;
        }
        if self.at == start {
            self.fail("expected a digit")
        } else {
            Ok(())
        }
    }

    fn number(&mut self) -> Result<Value, String> {
        let start = self.at;
        if self.text[self.at] == b'-' {
            self.at += 1;
        }
        self.digits()?;
        let mut whole = true;
        if self.text.get(self.at) == Some(&b'.') {
            self.at += 1;
            self.digits()?;
            whole = false;
        }
        if matches!(self.text.get(self.at), Some(b'e' | b'E')) {
            self.at += 1;
            if matches!(self.text.get(self.at), Some(b'+' | b'-')) {
                self.at += 1;
            }
            self.digits()?;
            whole = false;
        }
        let text = std::str::from_utf8(&self.text[start..self.at]).expect("ASCII");
        if whole {
            text.parse()
                .map(Value::Int)
                .or_else(|_| self.fail("an integer too big for an i64"))
        } else {
            Ok(Value::Decimal(text.to_owned()))
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn reads_what_the_report_writes() {
        let v = parse(r#"{"a": [1, -2, {"b": "x\"\\\n\u00e9"}], "c": null, "d": true, "e": {}}"#).unwrap();
        assert_eq!(v["a"][0].as_u64(), Some(1));
        assert_eq!(v["a"][1].as_i64(), Some(-2));
        let exact = parse("[-3071.999988555908203125, 1e3]").unwrap();
        assert_eq!(exact[0].as_number().as_deref(), Some("-3071.999988555908203125"));
        assert_eq!(exact[1], Value::Decimal("1e3".into()));
        assert_eq!(v["a"][2]["b"].as_str(), Some("x\"\\\né"));
        assert_eq!(v["c"], Value::Null);
        assert_eq!(v["d"], Value::Bool(true));
        assert_eq!(v["missing"][3]["deeper"], Value::Null);
        assert_eq!(v.keys(), ["a", "c", "d", "e"]);
    }

    #[test]
    fn refuses_what_isnt_json() {
        for bad in ["{", "[1,]", r#"{"a" 1}"#, "1.", "-", "[1] 2", r#""\q""#] {
            assert!(parse(bad).is_err(), "{bad}");
        }
    }
}
