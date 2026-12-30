//! Texts of the format to numbers of R and back. What R cannot hold exactly is not converted.

use extendr_api::prelude::*;

type Tokens = (Vec<String>, Vec<String>);

/// NULL when one of the values does not fit.
pub fn convert<'a>(values: impl Iterator<Item = Option<&'a str>>, kind: &str, (yes, no): &Tokens) -> Robj {
    fn all<'a, T, R: FromIterator<T> + Into<Robj>>(values: impl Iterator<Item = Option<&'a str>>, na: fn() -> T, of: impl Fn(&str) -> Option<T>) -> Robj {
        values.map(|v| v.map_or_else(|| Some(na()), &of)).collect::<Option<Vec<T>>>().map_or_else(|| ().into(), |v| v.into_iter().collect::<R>().into())
    }
    let number = |of: fn(&str) -> Option<f64>| move |s: &str| of(s).map(Rfloat::from);
    match kind {
        "text" => values.map(|v| v.map_or_else(Rstr::na, Rstr::from)).collect::<Strings>().into(),
        // the smallest 32-bit integer is NA in R
        "integer" => all::<Rint, Integers>(values, Rint::na, |s| s.parse::<i32>().ok().filter(|i| *i != i32::MIN).map(Rint::from)),
        "logical" => all::<Rbool, Logicals>(values, Rbool::na, |s| {
            if yes.iter().any(|t| t == s) { Some(true.into()) } else if no.iter().any(|t| t == s) { Some(false.into()) } else { None }
        }),
        "whole" => all::<Rfloat, Doubles>(values, Rfloat::na, number(whole)),
        "decimal" => all::<Rfloat, Doubles>(values, Rfloat::na, number(decimal)),
        "double" => all::<Rfloat, Doubles>(values, Rfloat::na, number(double)),
        "days" => all::<Rfloat, Doubles>(values, Rfloat::na, number(days)),
        "seconds" => all::<Rfloat, Doubles>(values, Rfloat::na, number(seconds)),
        "clock" => all::<Rfloat, Doubles>(values, Rfloat::na, number(clock)),
        _ => ().into(),
    }
}

/// Every whole number up to 2^53 is a double.
fn whole(s: &str) -> Option<f64> {
    s.parse::<i128>().ok().filter(|i| i.abs() <= 1 << 53).map(|i| i as f64)
}

/// A decimal with at most 15 digits comes back from a double as it was.
fn decimal(s: &str) -> Option<f64> {
    let digits = s.trim_start_matches(['+', '-']);
    if digits.is_empty() || !digits.bytes().all(|b| b.is_ascii_digit() || b == b'.') {
        return None;
    }
    let all = digits.replace('.', "");
    let kept = if digits.contains('.') { all.trim_end_matches('0') } else { &all };
    if kept.trim_start_matches('0').len() > 15 && whole(s).is_none() {
        return None;
    }
    s.parse().ok()
}

fn double(s: &str) -> Option<f64> {
    match s {
        "NaN" => Some(f64::NAN),
        "Infinity" => Some(f64::INFINITY),
        "-Infinity" => Some(f64::NEG_INFINITY),
        _ if s.bytes().any(|b| b.is_ascii_digit()) => s.parse().ok(),
        _ => None,
    }
}

fn digits(s: &str) -> Option<i64> {
    (!s.is_empty() && s.bytes().all(|b| b.is_ascii_digit())).then(|| s.parse().ok())?
}

/// Days since 1970-01-01.
fn days(s: &str) -> Option<f64> {
    let mut parts = s.split('-');
    let (y, m, d) = (digits(parts.next()?)?, digits(parts.next()?)?, digits(parts.next()?)?);
    if parts.next().is_some() || !(1..=12).contains(&m) || d < 1 {
        return None;
    }
    let n = from_civil(y, m, d);
    (civil(n) == (y, m, d)).then_some(n as f64)
}

fn from_civil(y: i64, m: i64, d: i64) -> i64 {
    let y = if m <= 2 { y - 1 } else { y };
    let era = y.div_euclid(400);
    let of_era = y - era * 400;
    let of_year = (153 * ((m + 9) % 12) + 2) / 5 + d - 1;
    era * 146_097 + of_era * 365 + of_era / 4 - of_era / 100 + of_year - 719_468
}

fn civil(n: i64) -> (i64, i64, i64) {
    let n = n + 719_468;
    let era = n.div_euclid(146_097);
    let of_era = n - era * 146_097;
    let y = (of_era - of_era / 1460 + of_era / 36_524 - of_era / 146_096) / 365;
    let of_year = of_era - (365 * y + y / 4 - y / 100);
    let p = (5 * of_year + 2) / 153;
    let m = if p < 10 { p + 3 } else { p - 9 };
    (y + era * 400 + i64::from(m <= 2), m, of_year - (153 * p + 2) / 5 + 1)
}

/// Seconds since midnight. A moment as a double is exact to a microsecond.
fn clock(s: &str) -> Option<f64> {
    let mut parts = s.split(':');
    let (h, m, sec) = (digits(parts.next()?)?, digits(parts.next()?)?, parts.next().unwrap_or("0"));
    let (sec, fraction) = sec.split_once('.').unwrap_or((sec, "0"));
    let (sec, fraction) = (digits(sec)?, fraction.trim_end_matches('0'));
    if parts.next().is_some() || h > 23 || m > 59 || sec > 59 || fraction.len() > 6 || !fraction.bytes().all(|b| b.is_ascii_digit()) {
        return None;
    }
    let micro = if fraction.is_empty() { 0 } else { format!("{fraction:0<6}").parse::<i64>().ok()? };
    Some((h * 3600 + m * 60 + sec) as f64 + micro as f64 / 1e6)
}

/// Seconds since 1970, in UTC; a text without an offset is taken as it is.
fn seconds(s: &str) -> Option<f64> {
    let (date, rest) = s.split_once(['T', ' '])?;
    let (time, offset) = match rest.find(['Z', '+', '-']) {
        Some(i) if &rest[i..] == "Z" => (&rest[..i], 0.0),
        Some(i) => {
            let shift = clock(&rest[i + 1..])?;
            (&rest[..i], if rest[i..].starts_with('-') { -shift } else { shift })
        }
        None => (rest, 0.0),
    };
    Some(days(date)? * 86_400.0 - offset + clock(time)?)
}

/// NaN of a kind that has none, and years that the format cannot write: None.
pub fn format(x: f64, kind: &str) -> Option<String> {
    let date = |n: i64| {
        let (y, m, d) = civil(n);
        (0..=9999).contains(&y).then(|| format!("{y:04}-{m:02}-{d:02}"))
    };
    let time = |micro: i64| {
        let (s, f) = (micro / 1_000_000, micro % 1_000_000);
        let fraction = if f == 0 { String::new() } else { format!(".{f:06}").trim_end_matches('0').to_owned() };
        format!("{:02}:{:02}:{:02}{fraction}", s / 3600, s / 60 % 60, s % 60)
    };
    if kind == "double" {
        return Some(match x {
            _ if x.is_nan() => "NaN".to_owned(),
            _ if x.is_infinite() => if x > 0.0 { "Infinity" } else { "-Infinity" }.to_owned(),
            _ if x == 0.0 || (1e-5..1e15).contains(&x.abs()) => x.to_string(),
            _ => format!("{x:e}"),
        });
    }
    if !x.is_finite() {
        return None;
    }
    match kind {
        "decimal" => Some(x.to_string()),
        "days" => date(x.floor() as i64),
        "clock" => (0.0..86_400.0).contains(&x).then(|| time((x * 1e6).round() as i64)),
        "seconds" | "moment" => {
            let whole = x.floor();
            let micro = (whole as i64).checked_mul(1_000_000)? + ((x - whole) * 1e6).round() as i64;
            Some(format!("{}T{}{}", date(micro.div_euclid(86_400_000_000))?, time(micro.rem_euclid(86_400_000_000)), if kind == "moment" { "Z" } else { "" }))
        }
        _ => None,
    }
}
