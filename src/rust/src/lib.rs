//! What R calls. Everything about the format is in the txtab library; here its results become R values.
//! Positions are from 0 on this side and from 1 in R. A failure is `list(error = "…")`: R makes a condition of it.

mod values;

use std::collections::HashSet;

use extendr_api::prelude::*;
use txtab::{Attrs, Changes, Directory, Doc, EXTENSIONS, Editor, NewTable, Parsed, Reader, Rows, Severity, SqlSource, Table, WriteError, ddl};

/// What R gave, or why it is not what is needed.
type Asked<T> = std::result::Result<T, extendr_api::Error>;

struct Handle(Doc);
struct Editing(Editor);

fn failure(e: impl std::fmt::Display) -> Robj {
    list!(error = e.to_string()).into()
}

fn result<T: Into<Robj>>(r: std::result::Result<T, impl std::fmt::Display>) -> Robj {
    r.map_or_else(failure, Into::into)
}

fn strings<S: AsRef<str>>(all: impl IntoIterator<Item = S>) -> Robj {
    all.into_iter().map(|s| Rstr::from(s.as_ref())).collect::<Strings>().into()
}

fn optional<S: AsRef<str>>(all: impl IntoIterator<Item = Option<S>>) -> Robj {
    all.into_iter().map(|s| s.map_or_else(Rstr::na, |s| Rstr::from(s.as_ref()))).collect::<Strings>().into()
}

fn maybe(s: Option<&str>) -> Robj {
    optional([s])
}

/// A position for R, or NA.
fn position(p: Option<usize>) -> Rint {
    p.and_then(|p| i32::try_from(p + 1).ok()).map_or_else(Rint::na, Rint::from)
}

fn count(n: Option<usize>) -> Robj {
    n.map_or_else(Rfloat::na, |n| Rfloat::from(n as f64)).into()
}

fn named<K: AsRef<str>>(items: impl IntoIterator<Item = (K, Robj)>) -> Robj {
    let (names, all): (Vec<String>, Vec<Robj>) = items.into_iter().map(|(k, v)| (k.as_ref().to_owned(), v)).unzip();
    let mut out: Robj = List::from_values(all).into();
    out.set_attrib(names_symbol(), strings(names)).expect("names of a list");
    out
}

fn attrs(a: &Attrs) -> Robj {
    named(a.iter().map(|(k, v)| (k, strings(v))))
}

fn meta(m: &txtab::IndexMap<String, String>) -> Robj {
    let mut out = strings(m.values());
    out.set_attrib(names_symbol(), strings(m.keys())).expect("names of a vector");
    out
}

fn table(t: &Table) -> Robj {
    let columns = t.columns.iter().map(|c| list!(attrs = attrs(&c.attrs), position = position(c.position), parsed = !c.parsed.is_empty()).into());
    let foreign = t.foreign_keys.iter().map(|f| {
        list!(
            columns = strings(&f.columns),
            table = f.table.as_str(),
            target = strings(&f.target),
            on_delete = maybe(f.on_delete.as_deref()),
            on_update = maybe(f.on_update.as_deref())
        )
        .into()
    });
    let sets = |all: &[Vec<String>]| List::from_values(all.iter().map(strings));
    named([
        ("name", maybe(t.name.as_deref())),
        ("nrow", count(t.read.then_some(t.records.len()))),
        ("rows", count(t.rows)),
        ("header", t.header.into()),
        ("cells", t.header_cells.as_ref().map_or_else(|| ().into(), strings)),
        ("width", count(t.width)),
        ("reference", maybe(t.reference.as_deref())),
        ("keys", attrs(&t.keys)),
        ("meta", meta(&t.meta)),
        ("columns", List::from_values(columns.collect::<Vec<Robj>>()).into()),
        ("primary_key", strings(&t.primary_key)),
        ("unique", sets(&t.unique).into()),
        ("index", sets(&t.index).into()),
        ("foreign_keys", List::from_values(foreign.collect::<Vec<Robj>>()).into()),
        ("labels", named(t.labels.iter().map(|(k, v)| (k, meta(v))))),
        ("aggregates", named(t.aggregates.iter().map(|(k, v)| (k, strings(v))))),
        ("links", named(t.links.iter().map(|(k, v)| (k, optional(v.iter().map(Option::as_deref)))))),
    ])
}

fn document(doc: Doc) -> Robj {
    let d = &doc.diagnostics;
    let severity = |x: &txtab::Diagnostic| match (x.validator_only(), x.severity()) {
        (true, _) => "verify",
        (_, Severity::Warn) => "warning",
        _ => "error",
    };
    let of = |f: fn(&txtab::Note) -> Option<&str>| optional(doc.notes.iter().map(f));
    let source = |script: bool| {
        optional(doc.sql.iter().map(move |s| match &s.source {
            SqlSource::Statement(x) if !script => Some(x),
            SqlSource::Script(x) if script => Some(x),
            _ => None,
        }))
    };
    let out = named([
        ("recognized", doc.recognized.into()),
        ("ok", doc.ok().into()),
        ("verified", doc.verified().into()),
        ("error", maybe(doc.error.as_ref().map(|e| e.to_string()).as_deref())),
        ("version", doc.version.as_str().into()),
        ("first_line", attrs(&doc.first_line)),
        ("meta", meta(&doc.meta)),
        ("tables", List::from_values(doc.tables.iter().map(table)).into()),
        (
            "notes",
            list!(
                table = doc.notes.iter().map(|n| position(n.table)).collect::<Integers>(),
                row = doc.notes.iter().map(|n| position(n.row)).collect::<Integers>(),
                col = of(|n| n.keys.get("col")),
                text = of(|n| Some(&n.text)),
                author = of(|n| n.keys.get("author")),
                created = of(|n| n.keys.get("created")),
                line = doc.notes.iter().map(|n| n.line as i32).collect::<Integers>(),
                keys = List::from_values(doc.notes.iter().map(|n| attrs(&n.keys)))
            )
            .into(),
        ),
        (
            "sql",
            list!(
                table = doc.sql.iter().map(|s| position(s.table)).collect::<Integers>(),
                keyword = strings(doc.sql.iter().map(|s| &s.keyword)),
                dialect = strings(doc.sql.iter().map(|s| &s.dialect)),
                statement = source(false),
                reference = source(true),
                line = doc.sql.iter().map(|s| s.line as i32).collect::<Integers>()
            )
            .into(),
        ),
        (
            "diagnostics",
            list!(
                line = d.iter().map(|x| if x.line > 0 { Rint::from(x.line as i32) } else { Rint::na() }).collect::<Integers>(),
                code = strings(d.iter().map(|x| x.code)),
                severity = strings(d.iter().map(severity)),
                fails_verify = d.iter().map(|x| Rbool::from(x.fails_verify())).collect::<Logicals>(),
                message = strings(d.iter().map(|x| x.message()))
            )
            .into(),
        ),
    ]);
    list!(doc = out, pointer = ExternalPtr::new(Handle(doc))).into()
}

fn reader(extensions: &Strings) -> Reader {
    let names: Vec<&str> = extensions.iter().map(AsRef::as_ref).collect();
    Reader::new().extensions(&names)
}

#[extendr]
fn rs_extensions() -> Robj {
    strings(EXTENSIONS)
}

#[extendr]
fn rs_load(path: &str, extensions: Strings) -> Robj {
    reader(&extensions).load(path).map_or_else(|e| failure(format!("{path}: {e}")), document)
}

#[extendr]
fn rs_parse(data: Raw, extensions: Strings, directory: Nullable<String>) -> Robj {
    let (data, reader) = (data.as_slice(), reader(&extensions));
    if data.starts_with(b"PK") {
        return document(reader.parse_archive(data.to_vec()));
    }
    document(match directory {
        Nullable::NotNull(d) => reader.files(Directory(d.into())).parse(data),
        Nullable::Null => reader.parse(data),
    })
}

/// The values of a column of the data. `parsed`: what the formats extension made of them. NULL: `kind` cannot hold them
/// all without a loss.
#[extendr]
fn rs_column(doc: ExternalPtr<Handle>, table: i32, position: i32, kind: &str, parsed: bool) -> Robj {
    let t = &doc.0.tables[table as usize];
    let p = position as usize;
    let c = t.column_at(p);
    let tokens = |k: &str, default: [&str; 2]| match c.map(|c| c.attrs.all(k)) {
        Some(all) if !all.is_empty() => all.to_vec(),
        _ => default.map(str::to_owned).to_vec(),
    };
    let booleans = (tokens("true", ["true", "1"]), tokens("false", ["false", "0"]));
    if parsed {
        let all = c.into_iter().flat_map(|c| &c.parsed).map(|v| match v {
            Some(Parsed::One(s)) => Some(s.as_str()),
            _ => None,
        });
        return values::convert(all, kind, &booleans);
    }
    values::convert(t.records.iter().map(|r| r[p].as_deref()), kind, &booleans)
}

/// The parts of the fields of a column with `separator`: all of them in a row, and how many each record has (NA: null).
#[extendr]
fn rs_parts(doc: ExternalPtr<Handle>, table: i32, position: i32) -> Robj {
    let c = doc.0.tables[table as usize].column_at(position as usize);
    let (mut all, mut sizes) = (Vec::new(), Vec::new());
    for v in c.into_iter().flat_map(|c| &c.parsed) {
        match v {
            Some(Parsed::Parts(parts)) => {
                sizes.push(Rint::from(parts.len() as i32));
                all.extend(parts.iter().map(Option::as_deref));
            }
            _ => sizes.push(Rint::na()),
        }
    }
    list!(values = optional(all), sizes = sizes.into_iter().collect::<Integers>()).into()
}

#[extendr]
fn rs_convert(values: Strings, kind: &str) -> Robj {
    values::convert(values.iter().map(text), kind, &Default::default())
}

#[extendr]
fn rs_format(values: Doubles, kind: &str) -> Robj {
    optional(values.iter().map(|x| if x.is_na() { None } else { values::format(x.0, kind) }))
}

fn text(s: &Rstr) -> Option<&str> {
    if s.is_na() { None } else { Some(s.as_ref()) }
}

#[extendr]
fn rs_markdown(doc: ExternalPtr<Handle>, title: &str) -> String {
    txtab::markdown(&doc.0, title)
}

#[extendr]
fn rs_peek(data: Raw) -> Robj {
    result(txtab::peek(data.as_slice().to_vec()).map(|s| maybe(s.as_deref())))
}

#[extendr]
fn rs_describe(data: Raw, name: &str, encoding: Nullable<String>, delim: Nullable<String>) -> Robj {
    let given = |x: Nullable<String>| if let Nullable::NotNull(s) = x { Some(s) } else { None };
    result(txtab::describe(data.as_slice(), name, given(encoding).as_deref(), given(delim).as_deref()))
}

/// Names that a column or a table can have.
#[extendr]
fn rs_identifiers(names: Strings) -> Robj {
    let mut used = HashSet::new();
    strings(names.iter().map(|n| txtab::identifier(n.as_ref(), &mut used)))
}

#[extendr]
fn rs_dialects() -> Robj {
    strings(ddl::dialects())
}

/// `schemas`: each table in its `schema=`.
fn script(doc: &Doc, dialect: &str, schemas: bool) -> std::result::Result<ddl::Script, ddl::DdlError> {
    if schemas { ddl::script_in_schemas(doc, dialect) } else { ddl::script(doc, dialect) }
}

#[extendr]
fn rs_script(doc: ExternalPtr<Handle>, dialect: &str, schemas: bool) -> Robj {
    result(script(&doc.0, dialect, schemas).map(|s| {
        let warnings = ddl::warnings(dialect).len() as i32;
        list!(before = strings(&s.before), after = strings(&s.after), notes = strings(&s.notes), general = warnings)
    }))
}

#[extendr]
fn rs_statements(doc: ExternalPtr<Handle>, dialect: &str, schemas: bool) -> Robj {
    let mut all = Vec::new();
    let done = script(&doc.0, dialect, schemas).and_then(|s| {
        ddl::statements::<ddl::DdlError>(&doc.0, dialect, &s, |q| {
            all.push(q.to_owned());
            Ok(())
        })
    });
    result(done.map(|()| strings(&all)))
}

#[extendr]
fn rs_sql_for(doc: ExternalPtr<Handle>, dialect: &str, keyword: Nullable<String>) -> Robj {
    let keyword = if let Nullable::NotNull(k) = keyword { Some(k) } else { None };
    result(ddl::sql_for(&doc.0, dialect, keyword.as_deref()).map(strings))
}

/// Columns of texts.
struct Columns<'a>(Vec<Vec<Option<&'a str>>>, usize);

impl Rows for Columns<'_> {
    fn rows(&mut self, each: &mut dyn FnMut(&[Option<&str>]) -> std::result::Result<(), WriteError>) -> std::result::Result<(), WriteError> {
        let mut record = Vec::with_capacity(self.0.len());
        for i in 0..self.1 {
            record.clear();
            record.extend(self.0.iter().map(|c| c[i]));
            each(&record)?;
        }
        Ok(())
    }
}

/// A named list of character vectors.
fn given(all: &List) -> Asked<Attrs> {
    let mut out = Attrs::new();
    for (k, v) in all.iter() {
        let v = Strings::try_from(v)?;
        out.set_all(k, v.iter().map(|s| s.as_ref().to_owned()).collect());
    }
    Ok(out)
}

struct Given {
    name: String,
    columns: Vec<Attrs>,
    keys: Attrs,
    lines: Vec<String>,
    values: Vec<Strings>,
    nrow: usize,
}

fn table_of(t: Robj) -> Asked<Given> {
    let t = List::try_from(t)?;
    let field = |k: &str| t.dollar(k);
    let list = |k: &str| field(k).and_then(List::try_from);
    Ok(Given {
        name: String::try_from(field("name")?)?,
        columns: list("columns")?.values().map(|c| given(&List::try_from(c)?)).collect::<Asked<_>>()?,
        keys: given(&list("keys")?)?,
        lines: Strings::try_from(field("lines")?)?.iter().map(|s| s.as_ref().to_owned()).collect(),
        values: list("values")?.values().map(Strings::try_from).collect::<Asked<_>>()?,
        nrow: i32::try_from(field("nrow")?)? as usize,
    })
}

/// Writes tables to a file; without a path, gives the bytes.
#[extendr]
fn rs_write(path: Nullable<String>, tables: List, lines: Strings) -> Robj {
    let tables: Vec<Given> = match tables.values().map(table_of).collect::<Asked<_>>() {
        Ok(t) => t,
        Err(e) => return failure(e),
    };
    let mut new: Vec<NewTable> = tables
        .iter()
        .map(|t| {
            let columns = t.values.iter().map(|c| c.iter().map(text).collect()).collect();
            let mut n = NewTable::new(&t.name, t.columns.clone(), Columns(columns, t.nrow));
            n.keys = t.keys.clone();
            n.lines = t.lines.clone();
            n
        })
        .collect();
    let lines: Vec<&str> = lines.iter().map(AsRef::as_ref).collect();
    match path {
        Nullable::NotNull(p) => result(txtab::write_file(&p, &mut new, &lines).map(|_| true)),
        Nullable::Null => {
            let mut out = Vec::new();
            result(txtab::write(&mut out, &mut new, &lines).map(|_| Raw::from_bytes(&out)))
        }
    }
}

#[extendr]
fn rs_edit(path: &str) -> Robj {
    result(Editor::load(path).map(|e| ExternalPtr::new(Editing(e))))
}

/// The tables of a file that is edited.
#[extendr]
fn rs_edit_tables(e: ExternalPtr<Editing>) -> Robj {
    let t = &e.0.tables;
    list!(name = optional(t.iter().map(|t| t.table.name.as_deref())), nrow = t.iter().map(|t| t.rows.len() as i32).collect::<Vec<i32>>()).into()
}

#[extendr]
fn rs_edit_values(e: ExternalPtr<Editing>, table: i32, column: &str) -> Robj {
    let t = &e.0.tables[table as usize];
    match place(&t.table, column) {
        Some(p) => optional(t.rows.iter().map(|r| r.values[p].as_deref())),
        None => failure(format!("{}: no column {column}", t.table.label())),
    }
}

/// A column by its name or header cell; `#3` is the one at a position.
fn place(t: &Table, column: &str) -> Option<usize> {
    let at = |s: &str| s.parse::<usize>().ok().filter(|p| t.width.is_some_and(|w| *p < w));
    t.position_of(column).or_else(|| at(column.strip_prefix('#')?))
}

#[extendr]
fn rs_edit_set(mut e: ExternalPtr<Editing>, table: i32, rows: Integers, column: &str, values: Strings) -> Robj {
    let t = &mut e.0.tables[table as usize];
    let Some(p) = place(&t.table, column) else { return failure(format!("{}: no column {column}", t.table.label())) };
    for (r, v) in rows.iter().zip(values.iter()) {
        let r = r.0 as usize;
        let Some(row) = t.rows.get_mut(r) else { return failure(format!("no record {}", r + 1)) };
        row.values[p] = text(v).map(str::to_owned);
    }
    true.into()
}

/// Keeps these records, in this order.
#[extendr]
fn rs_edit_rows(mut e: ExternalPtr<Editing>, table: i32, rows: Integers) -> Robj {
    let t = &mut e.0.tables[table as usize];
    let mut seen = HashSet::new();
    let order: Vec<usize> = rows.iter().map(|r| r.0 as usize).collect();
    if let Some(r) = order.iter().find(|r| **r >= t.rows.len() || !seen.insert(**r)) {
        return failure(if *r >= t.rows.len() { format!("no record {}", r + 1) } else { format!("record {} twice", r + 1) });
    }
    let mut old: Vec<_> = t.rows.drain(..).map(Some).collect();
    t.rows = order.into_iter().filter_map(|r| old[r].take()).collect();
    true.into()
}

/// A new record; `at` is negative for the end.
#[extendr]
fn rs_edit_add(mut e: ExternalPtr<Editing>, table: i32, columns: Strings, values: Strings, at: i32) -> Robj {
    let t = &mut e.0.tables[table as usize];
    if t.table.reference.is_none() && usize::try_from(at).is_ok_and(|a| a > t.rows.len()) {
        return failure(format!("no place {}", at + 1));
    }
    let mut new = Vec::new();
    if t.table.reference.is_none() {
        for (c, v) in columns.iter().zip(values.iter()) {
            let Some(p) = place(&t.table, c.as_ref()) else { return failure(format!("{}: no column {}", t.table.label(), c.as_ref())) };
            new.push((p, text(v).map(str::to_owned)));
        }
    }
    result(t.add(&[], usize::try_from(at).ok()).map(|row| {
        for (p, v) in new {
            row.values[p] = v;
        }
        true
    }))
}

/// Changes the line of a column, or of the table when there is no column.
#[extendr]
fn rs_edit_keys(mut e: ExternalPtr<Editing>, table: i32, column: Nullable<String>, keys: List) -> Robj {
    let keys = match given(&keys) {
        Ok(k) => k,
        Err(e) => return failure(e),
    };
    let values: Vec<(&str, Vec<&str>)> = keys.iter().map(|(k, v)| (k, v.iter().map(String::as_str).collect())).collect();
    let values: Vec<(&str, &[&str])> = values.iter().map(|(k, v)| (*k, &v[..])).collect();
    let changes: &Changes = &values;
    let t = &mut e.0.tables[table as usize];
    result(match column {
        Nullable::NotNull(c) => t.set_column(&c, changes),
        Nullable::Null => t.set(changes),
    }
    .map(|()| true))
}

#[extendr]
fn rs_edit_bytes(e: ExternalPtr<Editing>) -> Robj {
    result(e.0.bytes().map(|b| Raw::from_bytes(&b)))
}

extendr_module! {
    mod txtab;
    fn rs_extensions;
    fn rs_load;
    fn rs_parse;
    fn rs_column;
    fn rs_parts;
    fn rs_convert;
    fn rs_format;
    fn rs_markdown;
    fn rs_peek;
    fn rs_describe;
    fn rs_identifiers;
    fn rs_dialects;
    fn rs_script;
    fn rs_statements;
    fn rs_sql_for;
    fn rs_write;
    fn rs_edit;
    fn rs_edit_tables;
    fn rs_edit_values;
    fn rs_edit_set;
    fn rs_edit_rows;
    fn rs_edit_add;
    fn rs_edit_keys;
    fn rs_edit_bytes;
}
