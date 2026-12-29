//! Runs R files on GNU R and on Ru, one top-level expression at a time, and reports every
//! difference in what they print, warnings and errors included.
//!
//! The `oracle` crate holds recorded cases and compares whole files. This tool judges each
//! expression on its own, so one early error doesn't hide the rest of a file, and it needs no
//! recordings: any folder of R files will do.

mod scripts;

use std::path::{Path, PathBuf};

pub type Result<T> = std::result::Result<T, String>;

pub struct Options {
    reference: PathBuf,
    ru: PathBuf,
    jobs: usize,
    verbose: bool,
    paths: Vec<PathBuf>,
}

fn options() -> Result<Options> {
    let mut args = std::env::args().skip(1);
    let jobs = std::thread::available_parallelism().map_or(1, |n| n.get());
    let mut options = Options {
        reference: "Rscript".into(),
        ru: "ry".into(),
        jobs,
        verbose: false,
        paths: Vec::new(),
    };
    while let Some(arg) = args.next() {
        let mut value = || args.next().ok_or(format!("{arg} needs a value"));
        match arg.as_str() {
            "--verbose" => options.verbose = true,
            "--reference" => options.reference = value()?.into(),
            "--ru" => options.ru = value()?.into(),
            "--jobs" => options.jobs = value()?.parse().map_err(|_| "--jobs needs a number")?,
            _ => options.paths.push(arg.into()),
        }
    }
    if options.paths.is_empty() {
        return Err(
            "usage: ru-compare [--reference RSCRIPT] [--ru RY] [--jobs N] [--verbose] PATH..."
                .into(),
        );
    }
    options.jobs = options.jobs.max(1);
    Ok(options)
}

pub fn collect(path: &Path, files: &mut Vec<PathBuf>) -> Result<()> {
    let fail = |error| format!("cannot read {}: {error}", path.display());
    if path.is_dir() {
        for entry in std::fs::read_dir(path).map_err(fail)? {
            let entry = entry.map_err(fail)?.path();
            if !entry.is_symlink() {
                collect(&entry, files)?;
            }
        }
    } else if path.extension().is_some_and(|e| e == "R" || e == "r") {
        files.push(std::fs::canonicalize(path).map_err(fail)?);
    }
    Ok(())
}

fn main() -> std::process::ExitCode {
    match options().and_then(|options| scripts::compare(&options)) {
        Ok(true) => std::process::ExitCode::SUCCESS,
        Ok(false) => std::process::ExitCode::FAILURE,
        Err(message) => {
            eprintln!("{message}");
            std::process::ExitCode::from(2)
        }
    }
}
