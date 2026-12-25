use ariadne::{self, Label, ReportKind, Source};
use atma::addr::{Align, Offset};
use atma::asm::{AsmError, assemble_source};
use atma::db::{AdsEnvironment, AdsError, AdsTermination};
use atma::error::{Errs, SourceError, SrcCache, SrcCacheError, SrcLoc};
use atma::link::{LinkConfig, LinkError};
use atma::obj::{BinaryIo, ObjFile};
use atma::parse::SymbolTable;
use atma::system::{BinaryFormat, load_binary_with_format};
use clap::builder::{PossibleValuesParser, TypedValueParser};
use clap::{Parser, Subcommand};
use rustyline::error::ReadlineError;
use std::collections::hash_map;
use std::collections::{HashMap, HashSet};
use std::fmt::{Debug, Display};
use std::fs;
use std::io::{self, Read, Write};
use std::path::PathBuf;
use std::process::ExitCode;
use std::rc::Rc;
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};

//===========================================================================//

#[derive(Parser)]
#[clap(author, about, long_about = None, version)]
struct Cli {
    #[clap(subcommand)]
    command: Command,
}

#[derive(Subcommand)]
enum Command {
    /// Assembles a source file into an object file.
    Asm {
        /// Set a configuration flag.
        #[arg(short = 'C', long, value_name = "KEY[=VAL]",
              value_parser = cfg_parser)]
        cfg: Vec<(String, String)>,
        /// The source file to assemble.
        source: PathBuf,
        /// The path of the output file.
        #[arg(short, long)]
        output: Option<PathBuf>,
    },
    /// Simulates and debugs a compiled binary.
    Db {
        /// Set a configuration flag.
        #[arg(short = 'C', long, value_name = "KEY[=VAL]",
              value_parser = cfg_parser)]
        cfg: Vec<(String, String)>,
        /// The format of the binary file.
        #[arg(short, long, default_value="auto",
              value_parser = binary_format_parser())]
        format: BinaryFormat,
        /// Read in a symbol map from this path.
        #[arg(short = 'M', long)]
        map: Option<PathBuf>,
        /// The compiled binary file to load and debug.
        binary: PathBuf,
        /// The debugger script to run, or none for interactive mode.
        script: Option<PathBuf>,
    },
    /// Links object files together.
    Ld {
        /// Set a configuration flag.
        #[arg(short = 'C', long, value_name = "KEY[=VAL]",
              value_parser = cfg_parser)]
        cfg: Vec<(String, String)>,
        /// The linker configuration file.
        config: PathBuf,
        /// The object files to link together.
        objects: Vec<PathBuf>,
        /// Output the symbol map to this path.
        #[arg(short = 'M', long)]
        map: Option<PathBuf>,
        /// Output the linked binary to this path.
        #[arg(short, long)]
        output: Option<PathBuf>,
    },
    /// Displays information from an object file.
    Obj {
        /// The object file to inspect.
        objfile: PathBuf,
    },
}

//===========================================================================//

const ALL_BINARY_FORMATS: &[(BinaryFormat, &str)] = &[
    (BinaryFormat::Auto, "auto"),
    (BinaryFormat::Gb, "gb"),
    (BinaryFormat::Gbs, "gbs"),
    (BinaryFormat::Nes, "nes"),
    (BinaryFormat::Nsf, "nsf"),
    (BinaryFormat::Sfc, "sfc"),
    (BinaryFormat::Sim65, "sim65"),
    (BinaryFormat::Spc, "spc"),
];

fn binary_format_parser() -> impl TypedValueParser {
    PossibleValuesParser::new(ALL_BINARY_FORMATS.iter().map(|(_, name)| name))
        .map(|s| {
            ALL_BINARY_FORMATS.iter().find(|(_, name)| name == &s).unwrap().0
        })
}

fn cfg_parser(string: &str) -> Result<(String, String), String> {
    if string.is_empty() {
        return Err("key cannot be empty".to_string());
    }
    match string.split_once('=') {
        Some((k, v)) => Ok((k.to_string(), v.to_string())),
        None => Ok((string.to_string(), string.to_string())),
    }
}

fn cfg_map(cfg: Vec<(String, String)>) -> HashMap<Rc<str>, Rc<str>> {
    cfg.into_iter().map(|(k, v)| (k.into(), v.into())).collect()
}

//===========================================================================//

enum CliError {
    Io(io::Error),
    Source(FileSrcCache, Errs<SourceError>),
}

impl From<io::Error> for CliError {
    fn from(error: io::Error) -> CliError {
        CliError::Io(error)
    }
}

impl From<ReadlineError> for CliError {
    fn from(error: ReadlineError) -> CliError {
        match error {
            ReadlineError::Io(error) => CliError::Io(error),
            other => CliError::Io(io::Error::other(other)),
        }
    }
}

//===========================================================================//

fn main() -> ExitCode {
    match run_cli() {
        Ok(()) => ExitCode::SUCCESS,
        Err(code) => code,
    }
}

fn run_cli() -> Result<(), ExitCode> {
    let result = match Cli::parse().command {
        Command::Asm { cfg, source, output } => {
            command_asm(cfg, source, output)
        }
        Command::Db { cfg, format, map, binary, script } => {
            command_db(cfg, format, map, binary, script)
        }
        Command::Ld { cfg, config, objects, map, output } => {
            command_ld(cfg, config, objects, map, output)
        }
        Command::Obj { objfile } => command_obj(objfile),
    };
    match result {
        Ok(()) => Ok(()),
        Err(CliError::Io(io_error)) => {
            report_io_error(io_error);
            Err(ExitCode::FAILURE)
        }
        Err(CliError::Source(mut cache, source_errors)) => {
            report_source_errors(&mut cache, source_errors);
            Err(ExitCode::FAILURE)
        }
    }
}

fn set_interrupt_handler(
    interrupted: Arc<AtomicBool>,
) -> Result<(), CliError> {
    ctrlc::set_handler(move || interrupted.store(true, Ordering::Relaxed))
        .map_err(|error| match error {
            ctrlc::Error::System(error) => CliError::Io(error),
            other => CliError::Io(io::Error::other(other)),
        })
}

//===========================================================================//

fn command_asm(
    cfg: Vec<(String, String)>,
    source_path: PathBuf,
    opt_output_path: Option<PathBuf>,
) -> Result<(), CliError> {
    let mut cache = FileSrcCache::new();
    let code = io::read_to_string(fs::File::open(&source_path)?)?;
    let path = Rc::<str>::from(source_path.to_string_lossy());
    let obj = match assemble_source(&mut cache, cfg_map(cfg), path, &code) {
        Ok(obj) => obj,
        Err(asm_errors) => {
            let source_errors = asm_errors.map(AsmError::to_source_error);
            return Err(CliError::Source(cache, source_errors));
        }
    };
    if let Some(output_path) = opt_output_path {
        let mut options = fs::OpenOptions::new();
        options.write(true).create(true).truncate(true);
        let writer = io::BufWriter::new(options.open(&output_path)?);
        let mut encoder = atma::obj::Encoder::new(writer);
        obj.write_to(&mut encoder)?;
        encoder.into_writer().flush()?;
    } else {
        dump_object_file(&obj);
    }
    Ok(())
}

//===========================================================================//

fn command_db(
    cfg: Vec<(String, String)>,
    binary_format: BinaryFormat,
    opt_map_path: Option<PathBuf>,
    binary_path: PathBuf,
    opt_ads_path: Option<PathBuf>,
) -> Result<(), CliError> {
    let mut cache = FileSrcCache::new();
    let symbols = if let Some(map_path) = opt_map_path {
        let file = fs::File::open(&map_path)?;
        let source = io::read_to_string(file)?;
        match SymbolTable::parse_source(&source) {
            Ok(symbols) => symbols,
            Err(parse_errors) => {
                let src_path = Rc::<str>::from(map_path.to_string_lossy());
                let source_errors =
                    parse_errors.map(|error| error.to_source_error(&src_path));
                return Err(CliError::Source(cache, source_errors));
            }
        }
    } else {
        SymbolTable::default()
    };
    let system = {
        let file = fs::File::open(&binary_path)?;
        load_binary_with_format(
            binary_format,
            &symbols,
            io::BufReader::new(file),
        )?
    };
    print!("{}", system.description());
    for (key, value) in system.metadata() {
        println!("{key}: {value}");
    }
    let mut ads_env = AdsEnvironment::create(system, &symbols, io::stdout());
    ads_env.set_cfg(cfg_map(cfg));
    if let Some(ads_path) = opt_ads_path {
        let file = fs::File::open(&ads_path)?;
        let source = io::read_to_string(file)?;
        let source_path = Rc::<str>::from(ads_path.to_string_lossy());
        match ads_env.append_program(&mut cache, source_path, &source) {
            Ok(()) => std::mem::drop(source),
            Err(ads_errors) => {
                let source_errors = ads_errors.map(AdsError::to_source_error);
                return Err(CliError::Source(cache, source_errors));
            }
        }
        loop {
            match ads_env.step() {
                Ok(AdsTermination::StillRunning) => {}
                Ok(AdsTermination::ProcessorHalted)
                | Ok(AdsTermination::ProgramFinished)
                | Ok(AdsTermination::Exit) => return Ok(()),
                Err(error) => {
                    let errs = Errs::one(error.to_source_error());
                    return Err(CliError::Source(cache, errs));
                }
            }
        }
    } else {
        let interrupted = Arc::new(AtomicBool::new(false));
        set_interrupt_handler(interrupted.clone())?;
        let mut editor = rustyline::DefaultEditor::new()?;
        let mut index = 0u64;
        loop {
            let path = Rc::<str>::from(format!("<{index}>"));
            index += 1;
            let code = match editor.readline(&format!("{path} ")) {
                Ok(mut line) => {
                    editor.add_history_entry(line.clone())?;
                    line.push('\n');
                    line
                }
                Err(ReadlineError::Eof) | Err(ReadlineError::Interrupted) => {
                    return Ok(());
                }
                Err(error) => return Err(error.into()),
            };
            cache.insert(path.clone(), code.clone());
            match ads_env.append_program(&mut cache, path, &code) {
                Ok(()) => {
                    interrupted.store(false, Ordering::Relaxed);
                    while !interrupted.load(Ordering::Relaxed) {
                        match ads_env.step() {
                            Ok(AdsTermination::StillRunning) => {}
                            Ok(AdsTermination::ProcessorHalted) => break,
                            Ok(AdsTermination::ProgramFinished) => break,
                            Ok(AdsTermination::Exit) => return Ok(()),
                            Err(error) => {
                                report_source_error(
                                    &mut cache,
                                    error.to_source_error(),
                                );
                                break;
                            }
                        }
                    }
                    ads_env.cancel();
                }
                Err(ads_errors) => report_source_errors(
                    &mut cache,
                    ads_errors.map(AdsError::to_source_error),
                ),
            }
        }
    }
}

//===========================================================================//

fn command_ld(
    cfg: Vec<(String, String)>,
    config_path: PathBuf,
    objfile_paths: Vec<PathBuf>,
    opt_map_path: Option<PathBuf>,
    opt_output_path: Option<PathBuf>,
) -> Result<(), CliError> {
    let mut cache = FileSrcCache::new();
    let config = {
        let code = io::read_to_string(fs::File::open(&config_path)?)?;
        let path = Rc::<str>::from(config_path.to_string_lossy());
        match LinkConfig::from_source(&mut cache, cfg_map(cfg), path, &code) {
            Ok(config) => config,
            Err(errs) => {
                let path = Rc::<str>::from(config_path.to_string_lossy());
                let source_errors =
                    errs.map(|error| error.to_source_error(&path));
                return Err(CliError::Source(cache, source_errors));
            }
        }
    };
    let object_files = {
        let mut objfiles = Vec::<ObjFile>::with_capacity(objfile_paths.len());
        for objfile_path in &objfile_paths {
            let reader = io::BufReader::new(fs::File::open(objfile_path)?);
            let mut decoder = atma::obj::Decoder::new(reader);
            objfiles.push(ObjFile::read_from(&mut decoder)?);
        }
        objfiles
    };
    let linked_binary = config.link_objects(object_files).map_err(|errs| {
        let source_errors = errs.map(LinkError::to_source_error);
        CliError::Source(cache, source_errors)
    })?;
    if let Some(map_path) = opt_map_path {
        let mut writer = io::BufWriter::new(fs::File::create(map_path)?);
        linked_binary.write_symbols_to(&mut writer)?;
        writer.flush()?;
    }
    if let Some(output_path) = opt_output_path {
        let mut writer = io::BufWriter::new(fs::File::create(output_path)?);
        linked_binary.write_to(&mut writer)?;
        writer.flush()?;
    } else {
        eprintln!("Link successful, but no output path was specified.");
    }
    Ok(())
}

//===========================================================================//

fn command_obj(objfile_path: PathBuf) -> Result<(), CliError> {
    let reader = io::BufReader::new(fs::File::open(&objfile_path)?);
    let mut decoder = atma::obj::Decoder::new(reader);
    let objfile = ObjFile::read_from(&mut decoder)?;
    dump_object_file(&objfile);
    Ok(())
}

fn dump_object_file(obj: &ObjFile) {
    for (index, chunk) in obj.chunks.iter().enumerate() {
        print!(
            "Chunk {index}: {:?}, size=${:x}",
            chunk.section_name, chunk.size
        );
        if chunk.align != Align::default() {
            print!(", align=${:x}", chunk.align);
        }
        if let Some(within) = chunk.within {
            print!(", within=${within:x}");
        }
        for symbol in chunk.symbols.iter() {
            print!("\n  - {:04x} {}", symbol.offset, symbol.name);
        }
        let symbol_offsets = chunk
            .symbols
            .iter()
            .map(|symbol| symbol.offset)
            .collect::<HashSet<Offset>>();
        for (index, &byte) in chunk.data.iter().enumerate() {
            match index % 16 {
                0 => print!("\n  "),
                8 => print!("  "),
                _ => {}
            }
            let offset = Offset::try_from(index).unwrap();
            let prefix =
                if symbol_offsets.contains(&offset) { ":" } else { " " };
            print!(" {}{byte:02x}", prefix);
        }
        println!();
    }
}

//===========================================================================//

enum CacheEntry {
    Utf8(String),
    Source(ariadne::Source),
}

impl CacheEntry {
    fn as_str(&self) -> &str {
        match self {
            Self::Utf8(string) => string.as_str(),
            Self::Source(source) => source.text(),
        }
    }

    fn as_source(&mut self) -> &ariadne::Source {
        match self {
            Self::Utf8(string) => {
                let source = ariadne::Source::from(std::mem::take(string));
                *self = Self::Source(source);
                let Self::Source(source) = self else {
                    unreachable!();
                };
                source
            }
            Self::Source(source) => source,
        }
    }
}

struct FileSrcCache {
    cache: HashMap<Rc<str>, CacheEntry>,
}

impl FileSrcCache {
    pub fn new() -> Self {
        Self { cache: HashMap::new() }
    }

    pub fn insert(&mut self, path: Rc<str>, contents: String) {
        self.cache.insert(path, CacheEntry::Utf8(contents));
    }

    fn ensure_cached(
        &mut self,
        path: Rc<str>,
    ) -> Result<&mut CacheEntry, SrcCacheError> {
        match self.cache.entry(path) {
            hash_map::Entry::Occupied(entry) => Ok(entry.into_mut()),
            hash_map::Entry::Vacant(entry) => {
                let mut file = fs::File::open(&**entry.key())
                    .map_err(SrcCacheError::Io)?;
                let mut data = Vec::new();
                file.read_to_end(&mut data).map_err(SrcCacheError::Io)?;
                match String::from_utf8(data) {
                    Ok(string) => Ok(entry.insert(CacheEntry::Utf8(string))),
                    Err(error) => Err(SrcCacheError::Utf8(error.utf8_error())),
                }
            }
        }
    }
}

impl SrcCache for FileSrcCache {
    fn fetch_and_write_data(
        &mut self,
        path: &Rc<str>,
        out: &mut Vec<u8>,
    ) -> Result<(), SrcCacheError> {
        if let Some(entry) = self.cache.get(path) {
            out.extend_from_slice(entry.as_str().as_bytes());
        } else {
            let mut file =
                fs::File::open(&**path).map_err(SrcCacheError::Io)?;
            file.read_to_end(out).map_err(SrcCacheError::Io)?;
        }
        Ok(())
    }

    fn fetch_or_get_cached_utf8<'a>(
        &'a mut self,
        path: &Rc<str>,
    ) -> Result<&'a str, SrcCacheError> {
        Ok(self.ensure_cached(path.clone())?.as_str())
    }
}

impl ariadne::Cache<Rc<str>> for FileSrcCache {
    type Storage = String;

    fn fetch(
        &mut self,
        path: &Rc<str>,
    ) -> Result<&ariadne::Source<String>, impl Debug> {
        Ok::<_, SrcCacheError>(self.ensure_cached(path.clone())?.as_source())
    }

    fn display<'a>(&self, path: &'a Rc<str>) -> Option<impl Display + 'a> {
        Some(Rc::as_ref(path))
    }
}

//===========================================================================//

fn report_source_errors(cache: &mut FileSrcCache, errors: Errs<SourceError>) {
    for error in errors {
        report_source_error(cache, error);
    }
}

fn report_source_error(
    cache: &mut impl ariadne::Cache<Rc<str>>,
    error: SourceError,
) {
    let mut color_generator = ariadne::ColorGenerator::new();
    let mut colors_by_loc = HashMap::<SrcLoc, ariadne::Color>::new();
    let error_loc = (error.loc.path.clone(), error.loc.span.byte_range());
    let mut builder = ariadne::Report::build(ReportKind::Error, error_loc)
        .with_config(make_report_config())
        .with_message(&error.message);
    for (index, label) in error.labels.into_iter().enumerate() {
        let color = *colors_by_loc
            .entry(label.loc.clone())
            .or_insert_with(|| color_generator.next());
        let label_loc = (label.loc.path, label.loc.span.byte_range());
        let mut report_label = Label::new(label_loc).with_order(index as i32);
        if !label.message.is_empty() {
            report_label = report_label.with_message(label.message);
        }
        builder.add_label(report_label.with_color(color));
    }
    for note in error.notes {
        builder.add_note(note);
    }
    builder.finish().print(cache).unwrap()
}

fn report_io_error(error: io::Error) {
    let span = ("", 0..0);
    ariadne::Report::build(ReportKind::Error, span)
        .with_config(make_report_config())
        .with_message(error)
        .finish()
        .print(("", Source::from("")))
        .unwrap()
}

fn make_report_config() -> ariadne::Config {
    ariadne::Config::new().with_index_type(ariadne::IndexType::Byte)
}

//===========================================================================//
