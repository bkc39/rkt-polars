//! A dtype as text, in the grammar `polars/private/dtype-text.rkt` prints
//! and reads: the canonical datum's Racket syntax, enum categories written
//! as strings, one space between items.

use crate::prelude::*;
use crate::time_zone_from_name;

pub(crate) const MAX_DTYPE_TEXT_DEPTH: usize = 256;

const MAX_DECIMAL_PRECISION: usize = 38;

fn unit_text(unit: TimeUnit) -> &'static str {
    match unit {
        TimeUnit::Nanoseconds => "nanoseconds",
        TimeUnit::Microseconds => "microseconds",
        TimeUnit::Milliseconds => "milliseconds",
    }
}

fn push_string(out: &mut String, value: &str) {
    out.push('"');
    for c in value.chars() {
        if c == '"' || c == '\\' {
            out.push('\\');
        }
        out.push(c);
    }
    out.push('"');
}

fn push_dtype(out: &mut String, dtype: &DataType) {
    let leaf = match dtype {
        DataType::Boolean => "boolean",
        DataType::Int8 => "int8",
        DataType::Int16 => "int16",
        DataType::Int32 => "int32",
        DataType::Int64 => "int64",
        DataType::UInt8 => "uint8",
        DataType::UInt16 => "uint16",
        DataType::UInt32 => "uint32",
        DataType::UInt64 => "uint64",
        DataType::Float32 => "float32",
        DataType::Float64 => "float64",
        DataType::String => "string",
        DataType::Binary => "binary",
        DataType::BinaryOffset => "binary-offset",
        DataType::Date => "date",
        DataType::Time => "time",
        DataType::Null => "null",
        DataType::Categorical(..) => "categorical",
        DataType::Datetime(unit, zone) => {
            out.push_str("(datetime ");
            out.push_str(unit_text(*unit));
            out.push(' ');
            match zone {
                Some(zone) => push_string(out, zone.as_str()),
                None => out.push_str("#f"),
            }
            out.push(')');
            return;
        }
        DataType::Duration(unit) => {
            out.push_str("(duration ");
            out.push_str(unit_text(*unit));
            out.push(')');
            return;
        }
        DataType::Decimal(precision, scale) => {
            out.push_str(&format!("(decimal {precision} {scale})"));
            return;
        }
        DataType::Enum(categories, _) => {
            out.push_str("(enum");
            for name in categories.categories().values_iter() {
                out.push(' ');
                push_string(out, name);
            }
            out.push(')');
            return;
        }
        DataType::List(inner) => {
            out.push_str("(list ");
            push_dtype(out, inner);
            out.push(')');
            return;
        }
        DataType::Array(inner, width) => {
            out.push_str("(array ");
            push_dtype(out, inner);
            out.push_str(&format!(" {width})"));
            return;
        }
        DataType::Struct(fields) => {
            out.push_str("(struct");
            for field in fields {
                out.push_str(" (");
                push_string(out, field.name().as_str());
                out.push(' ');
                push_dtype(out, field.dtype());
                out.push(')');
            }
            out.push(')');
            return;
        }
        _ => "unknown",
    };
    out.push_str(leaf);
}

/// Total over DataType; never panics.
pub(crate) fn dtype_to_text(dtype: &DataType) -> String {
    let mut out = String::new();
    push_dtype(&mut out, dtype);
    out
}

/// Whether any leaf is an Enum.
pub(crate) fn holds_enum(dtype: &DataType) -> bool {
    match dtype {
        DataType::Enum(..) => true,
        DataType::List(inner) | DataType::Array(inner, _) => holds_enum(inner),
        DataType::Struct(fields) => {
            fields.iter().any(|field| holds_enum(field.dtype()))
        }
        _ => false,
    }
}

fn leaf(word: &str) -> Option<DataType> {
    Some(match word {
        "boolean" => DataType::Boolean,
        "int8" => DataType::Int8,
        "int16" => DataType::Int16,
        "int32" => DataType::Int32,
        "int64" => DataType::Int64,
        "uint8" => DataType::UInt8,
        "uint16" => DataType::UInt16,
        "uint32" => DataType::UInt32,
        "uint64" => DataType::UInt64,
        "float32" => DataType::Float32,
        "float64" => DataType::Float64,
        "string" => DataType::String,
        "binary" => DataType::Binary,
        "binary-offset" => DataType::BinaryOffset,
        "date" => DataType::Date,
        "time" => DataType::Time,
        "null" => DataType::Null,
        "categorical" => DataType::from_categories(Categories::global()),
        _ => return None,
    })
}

struct Reader<'a> {
    text: &'a str,
    at: usize,
}

impl<'a> Reader<'a> {
    fn malformed(&self, what: &str) -> PolarsError {
        polars_err!(
            ComputeError: "malformed dtype text at byte {}: {}", self.at, what
        )
    }

    fn rest(&self) -> &'a str {
        &self.text[self.at..]
    }

    fn eat(&mut self, token: &str) -> bool {
        let found = self.rest().starts_with(token);
        if found {
            self.at += token.len();
        }
        found
    }

    fn expect(&mut self, token: &str, what: &str) -> PolarsResult<()> {
        if self.eat(token) {
            Ok(())
        } else {
            Err(self.malformed(what))
        }
    }

    fn space(&mut self) -> PolarsResult<()> {
        self.expect(" ", "expected ' '")
    }

    fn close(&mut self) -> PolarsResult<()> {
        self.expect(")", "expected ')'")
    }

    fn word(&mut self) -> &'a str {
        let rest = self.rest();
        let len = rest
            .find(|c: char| matches!(c, ' ' | '(' | ')' | '"'))
            .unwrap_or(rest.len());
        self.at += len;
        &rest[..len]
    }

    fn unit(&mut self) -> PolarsResult<TimeUnit> {
        let start = self.at;
        match self.word() {
            "nanoseconds" => Ok(TimeUnit::Nanoseconds),
            "microseconds" => Ok(TimeUnit::Microseconds),
            "milliseconds" => Ok(TimeUnit::Milliseconds),
            _ => {
                self.at = start;
                Err(self.malformed("expected a time unit"))
            }
        }
    }

    fn nat(&mut self) -> PolarsResult<usize> {
        let rest = self.rest();
        let len = if rest.starts_with('0') {
            1
        } else {
            rest.bytes().take_while(u8::is_ascii_digit).count()
        };
        if len == 0 {
            return Err(self.malformed("expected a natural number"));
        }
        let value = rest[..len]
            .parse::<usize>()
            .map_err(|_| self.malformed("number out of range"))?;
        self.at += len;
        Ok(value)
    }

    fn string(&mut self) -> PolarsResult<String> {
        if !self.eat("\"") {
            return Err(self.malformed("expected a string"));
        }
        let start = self.at;
        let mut out = String::new();
        let mut chars = self.rest().char_indices();
        while let Some((i, c)) = chars.next() {
            match c {
                '"' => {
                    self.at = start + i + 1;
                    return Ok(out);
                }
                '\\' => match chars.next() {
                    Some((_, escaped @ ('"' | '\\'))) => out.push(escaped),
                    _ => {
                        self.at = start + i;
                        return Err(self.malformed("invalid escape"));
                    }
                },
                c => out.push(c),
            }
        }
        self.at = self.text.len();
        Err(self.malformed("unterminated string"))
    }

    fn time_zone(&mut self) -> PolarsResult<Option<TimeZone>> {
        if self.eat("#f") {
            return Ok(None);
        }
        let name = self.string()?;
        time_zone_from_name(&name).map(Some)
    }

    fn decimal(&mut self) -> PolarsResult<DataType> {
        let at = self.at;
        let precision = self.nat()?;
        if !(1..=MAX_DECIMAL_PRECISION).contains(&precision) {
            self.at = at;
            return Err(self.malformed("number out of range"));
        }
        self.space()?;
        let at = self.at;
        let scale = self.nat()?;
        if scale > precision {
            self.at = at;
            return Err(self.malformed("number out of range"));
        }
        Ok(DataType::Decimal(precision, scale))
    }

    fn categories(&mut self) -> PolarsResult<DataType> {
        let mut names = Vec::new();
        while !self.eat(")") {
            if !self.eat(" ") {
                return Err(self.malformed("expected ')'"));
            }
            names.push(self.string()?);
        }
        let categories =
            FrozenCategories::new(names.iter().map(String::as_str))?;
        Ok(DataType::from_frozen_categories(categories))
    }

    fn fields(&mut self, depth: usize) -> PolarsResult<DataType> {
        let mut fields: Vec<Field> = Vec::new();
        while !self.eat(")") {
            if !self.eat(" (") {
                return Err(self.malformed("expected ')'"));
            }
            let name = self.string()?;
            if fields.iter().any(|field| field.name().as_str() == name) {
                polars_bail!(
                    ComputeError: "duplicate struct field name \"{}\"", name
                );
            }
            self.space()?;
            let dtype = self.dtype(depth + 1)?;
            self.close()?;
            fields.push(Field::new(PlSmallStr::from_string(name), dtype));
        }
        Ok(DataType::Struct(fields))
    }

    fn dtype(&mut self, depth: usize) -> PolarsResult<DataType> {
        let start = self.at;
        if !self.eat("(") {
            let word = self.word();
            if word == "unknown" {
                polars_bail!(ComputeError: "unknown is not a dtype to cast to");
            }
            return leaf(word).ok_or_else(|| {
                self.at = start;
                self.malformed("expected a dtype")
            });
        }
        let head = self.word();
        if matches!(head, "list" | "array" | "struct")
            && depth >= MAX_DTYPE_TEXT_DEPTH
        {
            polars_bail!(
                ComputeError: "dtype text nests deeper than {} levels",
                MAX_DTYPE_TEXT_DEPTH
            );
        }
        let dtype = match head {
            "list" => {
                self.space()?;
                DataType::List(Box::new(self.dtype(depth + 1)?))
            }
            "array" => {
                self.space()?;
                let inner = self.dtype(depth + 1)?;
                self.space()?;
                DataType::Array(Box::new(inner), self.nat()?)
            }
            "struct" => return self.fields(depth),
            "enum" => return self.categories(),
            "datetime" => {
                self.space()?;
                let unit = self.unit()?;
                self.space()?;
                DataType::Datetime(unit, self.time_zone()?)
            }
            "duration" => {
                self.space()?;
                DataType::Duration(self.unit()?)
            }
            "decimal" => {
                self.space()?;
                self.decimal()?
            }
            _ => {
                self.at = start;
                return Err(self.malformed("expected a dtype"));
            }
        };
        self.close()?;
        Ok(dtype)
    }
}

/// The dtype `text` spells; the inverse of `dtype_to_text` but on `unknown`.
pub(crate) fn dtype_from_text(text: &str) -> PolarsResult<DataType> {
    let mut reader = Reader { text, at: 0 };
    let dtype = reader.dtype(0)?;
    if reader.at != text.len() {
        return Err(reader.malformed("trailing text"));
    }
    Ok(dtype)
}
