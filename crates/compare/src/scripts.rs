//! Runs R scripts on GNU R and Ru, one top-level expression at a time, and sorts the outcomes.

use {
    crate::{Options, Result, collect},
    std::{
        collections::BTreeMap,
        path::{Path, PathBuf},
        process::{Command, Stdio},
        sync::{
            Mutex,
            atomic::{AtomicUsize, Ordering},
        },
        time::{Duration, Instant},
    },
};

const EACH: &str = include_str!("each.R");

#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Debug)]
enum Outcome {
    /// Both engines print the same, warnings and errors included.
    Same,
    /// Ru says it lacks something, instead of giving a wrong answer.
    Lacking,
    /// Ru stops with an error where GNU R doesn't, often because of something it lacked before.
    Refused,
    /// Ru gives another result without saying so. This must become zero.
    Different,
    /// Ru stopped before this expression.
    NotReached,
    /// GNU R itself fails for want of another package, so this shows nothing.
    OtherPackage,
    /// GNU R doesn't repeat its own result, as with the current time.
    Unstable,
}

/// What each expression printed, keyed by its number.
fn blocks(output: &[u8]) -> (BTreeMap<usize, String>, bool) {
    let text = String::from_utf8_lossy(output);
    let mut parts = text.split('\u{1}');
    parts.next();
    let (mut out, mut ended) = (BTreeMap::new(), false);
    for part in parts {
        let (head, body) = part.split_once('\n').unwrap_or((part, ""));
        match head.trim().parse() {
            Ok(number) => {
                out.insert(number, body.to_string());
            }
            Err(_) => ended |= head.starts_with("end"),
        }
    }
    (out, ended)
}

fn run(mut command: Command, folder: &Path, seconds: u64) -> Result<(Vec<u8>, String)> {
    let io = |error: std::io::Error| format!("cannot run {folder:?}: {error}");
    let _ = std::fs::remove_dir_all(folder);
    std::fs::create_dir_all(folder.join("work")).map_err(io)?;
    let (out, errors) = (folder.join("out"), folder.join("err"));
    let mut child = command
        .current_dir(folder.join("work"))
        .env("LC_ALL", "C.UTF-8")
        .env("TZ", "UTC")
        .env_remove("R_HOME")
        .stdin(Stdio::null())
        .stdout(std::fs::File::create(&out).map_err(io)?)
        .stderr(std::fs::File::create(&errors).map_err(io)?)
        .spawn()
        .map_err(io)?;
    let start = Instant::now();
    let mut note = String::new();
    loop {
        if let Some(status) = child.try_wait().map_err(io)? {
            if !status.success() {
                note = status.to_string();
            }
            break;
        }
        if start.elapsed() > Duration::from_secs(seconds) {
            let _ = child.kill();
            let _ = child.wait();
            note = format!("still running after {seconds} s");
            break;
        }
        std::thread::sleep(Duration::from_millis(5));
    }
    let tail: Vec<String> = String::from_utf8_lossy(&std::fs::read(&errors).map_err(io)?)
        .lines()
        .map(String::from)
        .collect();
    if !note.is_empty() {
        note = format!(
            "{note}: {}",
            tail[tail.len().saturating_sub(3)..].join(" | ")
        );
    }
    Ok((std::fs::read(&out).map_err(io)?, note))
}

struct Finding {
    file: PathBuf,
    number: usize,
    outcome: Outcome,
    reference: String,
    ours: String,
}

fn compare_script(
    options: &Options,
    driver: &Path,
    file: &Path,
    scratch: &Path,
) -> Result<Vec<Finding>> {
    let reference = |name: &str| {
        let mut command = Command::new(&options.reference);
        command.arg("--vanilla").arg(driver).arg(file);
        run(command, &scratch.join(name), 120).map(|(out, _)| blocks(&out).0)
    };
    let (first, second) = (reference("first")?, reference("second")?);
    let mut command = Command::new(&options.ru);
    command.arg("run").arg(driver).arg(file);
    let (out, note) = run(command, &scratch.join("ru"), 60)?;
    let (ours, ended) = blocks(&out);
    let last = ours.keys().last().copied().unwrap_or(0);
    let mut findings = Vec::new();
    for (&number, theirs) in &first {
        let mine = ours.get(&number);
        let outcome = if second.get(&number) != Some(theirs) {
            Outcome::Unstable
        } else if theirs.contains("could not find function")
            || theirs.contains("there is no package called")
        {
            Outcome::OtherPackage
        } else {
            match mine {
                None => Outcome::NotReached,
                Some(mine) if mine == theirs => Outcome::Same,
                Some(mine)
                    if mine.contains("is not implemented in ry")
                        || mine.contains("there is no package called") =>
                {
                    Outcome::Lacking
                }
                Some(_) if number == last && !ended => Outcome::NotReached,
                Some(mine) if mine.contains("Error in ") && !theirs.contains("Error in ") => {
                    Outcome::Refused
                }
                Some(_) => Outcome::Different,
            }
        };
        let mut ours = mine.cloned().unwrap_or_default();
        if number >= last && !ended {
            ours.push_str(&format!("[stopped: {note}]"));
        }
        findings.push(Finding {
            file: file.into(),
            number,
            outcome,
            reference: theirs.clone(),
            ours,
        });
    }
    Ok(findings)
}

pub fn compare(options: &Options) -> Result<bool> {
    let mut files = Vec::new();
    for path in &options.paths {
        collect(path, &mut files)?;
    }
    files.sort();
    if files.is_empty() {
        return Err("no R files found".into());
    }
    let scratch = std::env::temp_dir().join(format!("ru-compare-{}", std::process::id()));
    std::fs::create_dir_all(&scratch).map_err(|error| format!("scratch files: {error}"))?;
    let driver = scratch.join("each.R");
    std::fs::write(&driver, EACH).map_err(|error| format!("scratch files: {error}"))?;
    let (next, all) = (AtomicUsize::new(0), Mutex::new(Vec::new()));
    std::thread::scope(|scope| {
        for _ in 0..options.jobs {
            scope.spawn(|| {
                loop {
                    let index = next.fetch_add(1, Ordering::Relaxed);
                    let Some(file) = files.get(index) else { break };
                    let folder = scratch.join(format!("file-{index}"));
                    let result = compare_script(options, &driver, file, &folder);
                    let _ = std::fs::remove_dir_all(&folder);
                    all.lock().unwrap().push((index, result));
                }
            });
        }
    });
    let _ = std::fs::remove_dir_all(&scratch);
    let mut all = all.into_inner().unwrap();
    all.sort_by_key(|(index, _)| *index);
    let (mut counts, mut whole) = (BTreeMap::new(), 0);
    for (_, findings) in all {
        let findings = findings?;
        whole += findings.iter().all(|f| {
            matches!(
                f.outcome,
                Outcome::Same | Outcome::OtherPackage | Outcome::Unstable
            )
        }) as usize;
        for f in findings {
            *counts.entry(f.outcome).or_insert(0usize) += 1;
            let shown = match f.outcome {
                Outcome::Different => true,
                Outcome::Lacking | Outcome::Refused | Outcome::NotReached => options.verbose,
                _ => false,
            };
            if shown {
                println!(
                    "=== {} [{}] {:?}\n--- GNU R\n{}--- Ru\n{}",
                    f.file.display(),
                    f.number,
                    f.outcome,
                    f.reference,
                    f.ours
                );
            }
        }
    }
    let count = |outcome| counts.get(&outcome).copied().unwrap_or(0);
    let judged: usize = [
        Outcome::Same,
        Outcome::Lacking,
        Outcome::Refused,
        Outcome::Different,
        Outcome::NotReached,
    ]
    .map(count)
    .iter()
    .sum();
    println!(
        "{} files, {whole} without a difference. {judged} expressions judged: {} the same, {} where Ru says it lacks something, {} where only Ru stops with an error, {} silently different, {} not reached. Left out: {} that need other packages, {} that GNU R doesn't repeat.",
        files.len(),
        count(Outcome::Same),
        count(Outcome::Lacking),
        count(Outcome::Refused),
        count(Outcome::Different),
        count(Outcome::NotReached),
        count(Outcome::OtherPackage),
        count(Outcome::Unstable)
    );
    Ok(count(Outcome::Same) == judged)
}
