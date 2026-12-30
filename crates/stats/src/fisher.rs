// SPDX-License-Identifier: GPL-2.0-or-later
//
// This file is a modified translation into Rust of a C source of GNU R, and keeps its copyright
// notice:
//
// GNU R: src/library/stats/src/fexact.c
//     Copyright (C) 1999-2025 The R Core Team
//     Based on ACM TOMS643 (1993)
//
// Modifications Copyright (C) 2025-2026 Felix Andreas. This file is free software: you can
// redistribute it and/or modify it under the terms of the GNU General Public License as
// published by the Free Software Foundation, either version 2 of the License, or (at your
// option) any later version. It is distributed in the hope that it will be useful, but WITHOUT
// ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS FOR A
// PARTICULAR PURPOSE. See the GNU General Public License in LICENSE at the repository root.

//! Fisher's exact test for an r x c table: Mehta and Patel's network algorithm ("Algorithm 643:
//! FEXACT", ACM Transactions on Mathematical Software, 1986), in the revision by Clarkson, Fan
//! and Joe (1993) that GNU R follows.
//!
//! Tables with the observed margins are built column by column as paths through a network. A node
//! holds the sorted row sums that are left, since what can follow depends only on them, and the
//! lengths of the paths that reach it. Bounds on the longest and the shortest path from a node to
//! the end settle most paths at once. The order in which nodes are visited and paths are merged
//! decides how the probabilities round as they add up, so the steps, the hash tables and their
//! sizes are GNU R's, and so are the workspaces that prove too small. Callers catch those errors
//! to simulate the p-value instead.
//!
//! Vectors that the algorithm indexes from one leave their first element unused.

use {
    crate::routines::{integer_values, real_values},
    heap::object::Sexp,
    interp::{builtin_libraries::NativeCall, unwind::R, values},
    numeric::{c_format::format_g, rmath},
};

/// Path lengths closer than this are one length.
const TOLERANCE: f64 = 3.45254e-7;
/// A hash table's empty slot.
const EMPTY: i32 = -9999;
/// Marks a node whose remaining tables the chi-squared distribution does not approximate.
const NOT_APPROXIMATED: f64 = -9876.0;

const LARGEST_KEY: &str = "The hash table key cannot be computed because the largest key\n\
    is larger than the largest representable int.\n\
    The algorithm cannot proceed.\n\
    Reduce the workspace, consider using 'simulate.p.value=TRUE' or another algorithm.";

/// `Fexact(x, pars, workspace, mult)`: the p-value of Fisher's exact test for the table `x`.
/// `pars` holds the hybrid approximation's conditions: the expected count and the percentage of
/// cells that must reach it, and the least expected count of any cell.
pub unsafe fn fexact(call: &NativeCall<'_>) -> R<Sexp> {
    let x = call.arg(0);
    let Some([rows, columns]) =
        values::dims(x).and_then(|dims| <[usize; 2]>::try_from(&dims[..]).ok())
    else {
        return Err(call.error("'x' must be a matrix"));
    };
    let table = integer_values(x)?;
    let conditions = real_values(call.arg(1))?;
    let (&[expected, percentage, least, ..], true) =
        (&conditions[..], table.len() == rows * columns)
    else {
        return Err(call.error("invalid arguments"));
    };
    let workspace = values::as_integer_scalar(call.arg(2));
    let multiple = values::as_integer_scalar(call.arg(3));
    let hybrid = Hybrid {
        expected,
        percentage,
        least,
    };
    match p_value(&table, rows, columns, hybrid, workspace, multiple) {
        Ok(value) => values::real_vector(&[value]),
        Err(message) => Err(call.error(message)),
    }
}

/// When the chi-squared distribution may stand in for the tables that follow a node.
#[derive(Clone, Copy)]
struct Hybrid {
    expected: f64,
    percentage: f64,
    least: f64,
}

fn numbered(code: i32, message: &str) -> String {
    format!("FEXACT error {code}.\n{message}")
}

/// The sizes of the hash tables that a workspace, counted in integers, is divided into.
struct Sizes {
    /// Half the slots of the search for the longest path.
    half_stack: usize,
    /// The nodes of one stage.
    nodes: usize,
    /// The path lengths of one stage.
    lengths: usize,
}

impl Sizes {
    fn new(
        workspace: i32,
        multiple: i32,
        total: usize,
        rows: usize,
        columns: usize,
    ) -> Result<Sizes, String> {
        let most = i64::from(workspace / 2 * 2);
        let half_stack = (most / 1000).max(200);
        let (total, rows, columns) = (total as i64, rows as i64, columns as i64);
        let (wide, narrow) = (rows.max(columns), rows.min(columns));
        let margins = rows + columns + 1;
        let mut used = 0;
        let mut take = |count: i64, double: bool| {
            if double {
                used += used % 2 + 2 * count;
            } else {
                used += count;
            }
            if used > most {
                Err(numbered(40, "Out of workspace."))
            } else {
                Ok(used)
            }
        };
        take(total + 1, true)?;
        for count in [wide, wide, wide, narrow, narrow] {
            take(count, false)?;
        }
        take(
            (margins * 5 + 2 * margins * wide).max(wide * 7 + 4 * half_stack),
            false,
        )?;
        let used = take((wide + 1 + 2 * half_stack).max(margins), true)?;
        let multiple = i64::from(multiple);
        let share = 18 + 10 * multiple;
        if share <= 0 || multiple <= 0 {
            return Err(numbered(40, "Out of workspace."));
        }
        let nodes = (most - used) / share - 1;
        if multiple * nodes > i64::from(i32::MAX) {
            return Err(format!(
                "integer overflow would happen in 'mult * ldkey' = {}",
                format_g((multiple * nodes) as f64)
            ));
        }
        if nodes <= 0 {
            return Err(numbered(40, "Out of workspace."));
        }
        Ok(Sizes {
            half_stack: half_stack as usize,
            nodes: nodes as usize,
            lengths: (multiple * nodes) as usize,
        })
    }
}

/// The p-value of the table in column-major order (GNU R's `f2xact`).
#[contraction::contract]
fn p_value(
    table: &[i32],
    rows: usize,
    columns: usize,
    hybrid: Hybrid,
    workspace: i32,
    multiple: i32,
) -> Result<f64, String> {
    if table.iter().any(|&count| count < 0) {
        return Err(numbered(2, "All elements of TABLE must be nonnegative."));
    }
    let total: i64 = table.iter().map(|&count| i64::from(count)).sum();
    if total == 0 {
        return Err(numbered(
            3,
            "All elements of TABLE are zero.\nPRT and PRE are set to missing values.",
        ));
    }
    if total >= i64::from(i32::MAX) {
        return Err(numbered(40, "Out of workspace."));
    }
    let total = total as usize;
    let sizes = Sizes::new(workspace, multiple, total, rows, columns)?;
    if columns <= 1 {
        return Err(numbered(4, "NCOL must be at least 2"));
    }
    // The network's stages are the longer margin, and its nodes hold the shorter one.
    let swapped = rows > columns;
    let (wide, narrow) = (rows.max(columns), rows.min(columns));
    let cell = |stage: usize, part: usize| {
        table[if swapped {
            stage + part * rows
        } else {
            part + stage * rows
        }] as usize
    };
    let mut stages = vec![0; wide + 1];
    let mut left = vec![0; narrow + 1];
    for stage in 0..wide {
        for part in 0..narrow {
            stages[stage + 1] += cell(stage, part) as i32;
            left[part + 1] += cell(stage, part) as i32;
        }
    }
    stages[1..].sort_unstable();
    left[1..].sort_unstable();

    // A node's key is its row sums in mixed radix.
    let mut places = vec![1; narrow + 1];
    for part in 1..=narrow {
        if left[part] + 1 > i32::MAX / places[part] {
            return Err(numbered(if part < narrow { 5 } else { 501 }, LARGEST_KEY));
        }
        if part < narrow {
            places[part + 1] = places[part] * (left[part] + 1);
        }
    }

    let factorials = LogFactorials::new(total);
    let log_factorial = |count: i32| factorials.of(count);
    let mut observed = TOLERANCE;
    for stage in 0..wide {
        let mut length = 0.0;
        for part in 0..narrow {
            length += log_factorial(cell(stage, part) as i32);
        }
        observed += log_factorial(stages[stage + 1]) - length;
    }
    let denominator = factorials.multinomial(total as i32, &left[1..]);

    let mut network = Network::new(&sizes);
    let mut longest = LongestPath::new(wide, sizes.half_stack);
    let mut shortest = ShortestPath::new(rows + columns + 1, wide);
    let mut p_value = 0.0;
    let mut remaining = wide;
    let mut node = 1;
    loop {
        // Every daughter of the node `left` for the column `current`.
        let current = wide - remaining + 1;
        let after = remaining - 1;
        let mut column = Column::first(&left, stages[current]);
        let following = &stages[current + 1..];
        let total_after: i32 = following.iter().sum();
        while let Some(counts) = column.as_ref().map(|column| &column.counts) {
            let mut daughter: Vec<i32> = left[1..]
                .iter()
                .zip(&counts[1..])
                .map(|(&sum, &count)| sum - count)
                .collect();
            let mut zeros = 0;
            if after > 1 {
                daughter.sort_unstable();
                zeros = daughter.iter().take_while(|&&sum| sum == 0).count();
            }
            let positive = &daughter[zeros.min(narrow - 1)..];
            let step = factorials.multinomial(stages[current], &counts[1..]);
            let completion = factorials.multinomial(total_after, positive) - denominator + step;
            let mut key = 0;
            // Paths no longer than `all` count with everything that follows them, and those not
            // shorter than `none` do not count.
            let (none, all);
            let mut approximation = None;
            if after > 1 {
                for (&sum, &place) in daughter.iter().zip(&places[1..]) {
                    key += sum * place;
                }
                let slot = network.bound_slot(key)?;
                let mut threshold =
                    observed - log_factorial(following[0]) - log_factorial(following[1]) - step;
                for &sum in &following[2..] {
                    threshold -= log_factorial(sum);
                }
                if network.bounds[slot].longest > 0.0 {
                    let offset = observed - threshold - step;
                    let long = longest.find(positive, following, total_after, &factorials)?;
                    let short = shortest.find(positive, following, offset, &factorials);
                    let mut statistic = NOT_APPROXIMATED;
                    if hybrid.expected > 0.0
                        && f64::from(positive[0].wrapping_mul(following[0]))
                            > f64::from(total_after) * hybrid.least
                        && enough_large_cells(positive, following, total_after, hybrid)
                    {
                        let constant =
                            chi_squared_constant(positive, following, total_after, &factorials);
                        statistic = (observed - denominator) * -2.0 - constant;
                    }
                    network.bounds[slot] = Bounds {
                        longest: if long > 0.0 { 0.0 } else { long },
                        shortest: if short > 0.0 { 0.0 } else { short },
                        statistic,
                    };
                }
                let bounds = &network.bounds[slot];
                all = threshold - bounds.longest;
                none = threshold - bounds.shortest;
                if bounds.statistic != NOT_APPROXIMATED {
                    approximation = Some(bounds.statistic);
                }
            } else {
                none = observed - completion - denominator;
                all = none;
            }
            let mut daughter_slot = None;
            let mut path = network.first_path(node);
            while path > 0 {
                let Path { length, count, .. } = network.current_path(path as usize);
                if length <= all {
                    p_value += f64::from(count) * (length + completion).exp();
                } else if length < none {
                    if let Some(statistic) = approximation {
                        let freedom = ((positive.len() - 1) * (after - 1)) as f64;
                        let tail = rmath::pgamma(
                            (statistic + (length + completion) * 2.0).max(0.0) / 2.0,
                            freedom / 2.0,
                            1.0,
                            false,
                            true,
                        );
                        p_value += f64::from(count) * (length + completion + tail).exp();
                    } else {
                        network.put(length + step, count, key, &mut daughter_slot)?;
                    }
                }
                path = network.current_path(path as usize).next;
            }
            if !column.as_mut().is_some_and(|column| column.advance(&left)) {
                break;
            }
        }
        // The next node of this stage, or of the first later one that has any.
        loop {
            if let Some(next) = network.take_node(&mut left, &places) {
                node = next;
                break;
            }
            remaining -= 1;
            network.next_stage();
            if remaining < 2 {
                return Ok(p_value);
            }
        }
    }
}

/// Whether the share of large expected counts allows the chi-squared approximation.
fn enough_large_cells(rows: &[i32], columns: &[i32], total: i32, hybrid: Hybrid) -> bool {
    let large = rows
        .iter()
        .flat_map(|&row| columns.iter().map(move |&column| row.wrapping_mul(column)))
        .filter(|&product| f64::from(product) >= f64::from(total) * hybrid.expected)
        .count();
    (large * 100) as f64 >= (columns.len() * rows.len()) as f64 * hybrid.percentage
}

/// The part of the chi-squared approximation's statistic that depends only on the margins.
#[contraction::contract]
fn chi_squared_constant(
    rows: &[i32],
    columns: &[i32],
    total: i32,
    factorials: &LogFactorials,
) -> f64 {
    const LOG_TWO_PI: f64 = 1.837_877_066_409_345_5;
    let logarithm = |count: i32| factorials.of(count) - factorials.of(count - 1);
    let mut constant = 0.0;
    for &sum in rows {
        constant += logarithm(sum);
    }
    constant *= (columns.len() - 1) as f64;
    let others = (rows.len() - 1) as f64;
    for &sum in columns {
        constant += others * logarithm(sum);
    }
    let freedom = ((rows.len() - 1) * (columns.len() - 1)) as f64;
    constant += freedom * LOG_TWO_PI;
    let cells = (rows.len() * columns.len() - 1) as f64;
    constant -= cells * logarithm(total);
    constant
}

struct LogFactorials(Vec<f64>);

impl LogFactorials {
    /// `log(0!)` to `log(total!)`, by GNU R's recurrence, which takes a logarithm for the odd
    /// numbers only.
    fn new(total: usize) -> LogFactorials {
        let mut logs = vec![0.0; total.max(2) + 1];
        logs[2] = 2f64.ln();
        for odd in (3..=total).step_by(2) {
            logs[odd] = logs[odd - 1] + (odd as f64).ln();
            let even = odd + 1;
            if even <= total {
                logs[even] = logs[odd] + logs[2] + logs[even / 2] - logs[even / 2 - 1];
            }
        }
        LogFactorials(logs)
    }

    fn of(&self, count: i32) -> f64 {
        self.0[count as usize]
    }

    /// The logarithm of a multinomial coefficient (GNU R's `f9xact`).
    fn multinomial(&self, total: i32, parts: &[i32]) -> f64 {
        parts
            .iter()
            .fold(self.of(total), |value, &part| value - self.of(part))
    }
}

/// One column's counts, stepped through every column with its sum that the row sums allow
/// (GNU R's `f7xact`).
struct Column {
    counts: Vec<i32>,
    decrement: usize,
    increment: usize,
    /// The last row whose count can be positive.
    last: usize,
}

impl Column {
    /// The column that fills the largest rows first, or `None` when the rows are too small.
    fn first(rows: &[i32], sum: i32) -> Option<Column> {
        let mut counts = vec![0; rows.len()];
        let mut last = rows.len() - 1;
        let mut row = rows.len();
        let mut left = sum;
        loop {
            row -= 1;
            counts[row] = left.min(rows[row]);
            left -= counts[row];
            if counts[last] == 0 {
                last -= 1;
            }
            if left <= 0 || row == 1 {
                break;
            }
        }
        (left == 0).then_some(Column {
            counts,
            decrement: row,
            increment: 0,
            last,
        })
    }

    /// Whether there was another column to step to.
    fn advance(&mut self, rows: &[i32]) -> bool {
        let counts = &mut self.counts;
        if self.increment == 0 {
            self.increment = 1;
            while counts[self.increment] == rows[self.increment] {
                self.increment += 1;
            }
        }
        if counts[self.decrement] > 0 && self.decrement > self.increment {
            counts[self.decrement] -= 1;
            self.decrement -= 1;
            while rows[self.decrement] == 0 {
                self.decrement -= 1;
            }
            let mut row = self.decrement;
            while counts[row] >= rows[row] {
                row -= 1;
            }
            counts[row] += 1;
            if row == self.increment && counts[row] == rows[row] {
                self.increment = self.decrement;
            }
            return true;
        }
        loop {
            let Some(source) = (self.decrement + 1..=self.last).find(|&row| counts[row] > 0) else {
                return false;
            };
            // Takes one count from `source` and moves it, with all before it, to the rows just
            // before `source`.
            let mut moved = 1;
            for count in &mut counts[1..=self.decrement] {
                moved += *count;
                *count = 0;
            }
            self.decrement = source;
            loop {
                self.decrement -= 1;
                let count = moved.min(rows[self.decrement]);
                counts[self.decrement] = count;
                moved -= count;
                if moved <= 0 || self.decrement == 1 {
                    break;
                }
            }
            if moved > 0 {
                if source == self.last {
                    return false;
                }
                self.decrement = source;
                continue;
            }
            counts[source] -= 1;
            self.increment = 1;
            while self.increment <= self.decrement && counts[self.increment] >= rows[self.increment]
            {
                self.increment += 1;
            }
            return true;
        }
    }
}

/// Bounds on the paths from a node to the end.
#[derive(Clone, Copy)]
struct Bounds {
    /// Positive until the bounds are known.
    longest: f64,
    shortest: f64,
    /// The chi-squared statistic's part for the node, or [`NOT_APPROXIMATED`].
    statistic: f64,
}

/// The paths of one length that reach a node.
#[derive(Clone, Copy, Default)]
struct Path {
    length: f64,
    count: i32,
    /// The node's next path in the order they are read, or -1.
    next: i32,
    /// The subtrees of longer and of shorter paths, or -1.
    longer: i32,
    shorter: i32,
}

/// The nodes of a stage: a hash table of keys, each with the first of its paths.
struct Stage {
    keys: Vec<i32>,
    first: Vec<i32>,
    /// Numbered from one.
    paths: Vec<Path>,
}

struct Network {
    /// The keys whose bounds are known, and the bounds.
    bound_keys: Vec<i32>,
    bounds: Vec<Bounds>,
    current: Stage,
    next: Stage,
    /// The slot of the node last taken from `current`.
    last: usize,
    /// The paths in `next`.
    stored: usize,
}

impl Network {
    fn new(sizes: &Sizes) -> Network {
        let stage = || Stage {
            keys: vec![EMPTY; sizes.nodes],
            first: vec![0; sizes.nodes],
            paths: vec![Path::default(); sizes.lengths + 1],
        };
        let mut current = stage();
        current.first[0] = 1;
        current.paths[1] = Path {
            length: 0.0,
            count: 1,
            next: -1,
            longer: -1,
            shorter: -1,
        };
        Network {
            bound_keys: vec![EMPTY; 2 * sizes.nodes],
            bounds: vec![
                Bounds {
                    longest: 1.0,
                    shortest: 1.0,
                    statistic: NOT_APPROXIMATED,
                };
                2 * sizes.nodes
            ],
            current,
            next: stage(),
            last: sizes.nodes,
            stored: 0,
        }
    }

    fn first_path(&self, node: usize) -> i32 {
        self.current.first[node - 1]
    }

    fn current_path(&self, path: usize) -> Path {
        self.current.paths[path]
    }

    /// The slot of `key`'s bounds.
    fn bound_slot(&mut self, key: i32) -> Result<usize, String> {
        let slots = self.bound_keys.len();
        let home = key as usize % slots;
        for slot in (home..slots).chain(0..home) {
            if self.bound_keys[slot] == key {
                return Ok(slot);
            }
            if self.bound_keys[slot] < 0 {
                self.bound_keys[slot] = key;
                self.bounds[slot].longest = 1.0;
                return Ok(slot);
            }
        }
        Err(format!(
            "FEXACT error 6.  LDKEY={} is too small for this problem,\n  (ii := key2[itp={}] = {}, ldstp={})\nTry increasing the size of the workspace and possibly 'mult'",
            slots / 2,
            home + 1,
            self.bound_keys[(home + slots - 1) % slots],
            self.next.paths.len() - 1
        ))
    }

    /// Adds `count` paths of `length` to the node `key` of the next stage (GNU R's `f5xact`).
    /// `known` keeps the node's slot from one path to the next.
    fn put(
        &mut self,
        length: f64,
        count: i32,
        key: i32,
        known: &mut Option<usize>,
    ) -> Result<(), String> {
        let most = self.next.paths.len() - 1;
        let new_path = Path {
            length,
            count,
            next: -1,
            longer: -1,
            shorter: -1,
        };
        let slot = match *known {
            Some(slot) => slot,
            None => {
                let slots = self.next.keys.len();
                let home = key as usize % slots;
                let Some(slot) = (home..slots)
                    .chain(0..home)
                    .find(|&slot| self.next.keys[slot] == key || self.next.keys[slot] < 0)
                else {
                    return Err(format!(
                        "FEXACT error 6 (f5xact).  LDKEY={slots} is too small for this problem: kval={key}.\nTry increasing the size of the workspace."
                    ));
                };
                *known = Some(slot);
                if self.next.keys[slot] < 0 {
                    self.next.keys[slot] = key;
                    self.stored += 1;
                    self.next.first[slot] = self.stored as i32;
                    if self.stored > most {
                        return Err(format!(
                            "FEXACT error 7(update key). LDSTP={most} is too small for this problem,\n  (kval={key}, itop-ldstp={}).\nIncrease workspace or consider using 'simulate.p.value=TRUE'.",
                            self.stored - most
                        ));
                    }
                    self.next.paths[self.stored] = new_path;
                    return Ok(());
                }
                slot
            }
        };
        let (low, high) = (length - TOLERANCE, length + TOLERANCE);
        let first = self.next.first[slot];
        let mut parent = first as usize;
        let longer = loop {
            let path = &mut self.next.paths[parent];
            let longer = path.length < low;
            if !longer && !(path.length > high) {
                if i32::MAX - path.count < count {
                    return Err("integer overflow in exact computation".to_owned());
                }
                path.count += count;
                return Ok(());
            }
            let child = if longer { path.longer } else { path.shorter };
            if child <= 0 {
                break longer;
            }
            parent = child as usize;
        };
        self.stored += 1;
        if self.stored > most {
            return Err(format!(
                "FEXACT error 7(location). LDSTP={most} is too small for this problem,\n  (pastp={}, ipn_0:=ipoin[itp={slot}]={first}, stp[ipn_0]={}).\nIncrease workspace or consider using 'simulate.p.value=TRUE'",
                format_g(length),
                format_g(self.next.paths[first as usize].length)
            ));
        }
        let added = self.stored as i32;
        let path = &mut self.next.paths[parent];
        if longer {
            path.longer = added;
        } else {
            path.shorter = added;
        }
        let next = std::mem::replace(&mut path.next, added);
        self.next.paths[self.stored] = Path { next, ..new_path };
        Ok(())
    }

    /// Takes the next node of the current stage, writes its row sums and returns its number, or
    /// `None` when the stage has no more (GNU R's `f6xact`).
    fn take_node(&mut self, rows: &mut [i32], places: &[i32]) -> Option<usize> {
        let slots = self.current.keys.len();
        let Some(slot) = (self.last..slots).find(|&slot| self.current.keys[slot] >= 0) else {
            self.last = 0;
            return None;
        };
        self.last = slot + 1;
        let mut key = std::mem::replace(&mut self.current.keys[slot], EMPTY);
        for row in (2..rows.len()).rev() {
            rows[row] = key / places[row];
            key %= places[row];
        }
        rows[1] = key;
        Some(slot + 1)
    }

    fn next_stage(&mut self) {
        std::mem::swap(&mut self.current, &mut self.next);
        self.stored = 0;
        self.bound_keys.fill(EMPTY);
    }
}

/// The search for the longest path through the tables with given margins (GNU R's `f3xact`), a
/// dynamic program over the rows. Its two halves hold the nodes of a stage and of the next one.
struct LongestPath {
    half: usize,
    columns: Vec<i32>,
    rows: Vec<i32>,
    sorted: Vec<i32>,
    lower: Vec<i32>,
    row_left: Vec<i32>,
    total_left: Vec<i32>,
    choices: Vec<i32>,
    slots: Vec<usize>,
    keys: Vec<i32>,
    values: Vec<f64>,
    lengths: Vec<f64>,
}

impl LongestPath {
    fn new(wide: usize, half: usize) -> LongestPath {
        let margin = || vec![0; wide + 2];
        LongestPath {
            half,
            columns: margin(),
            rows: margin(),
            sorted: margin(),
            lower: margin(),
            row_left: margin(),
            total_left: margin(),
            choices: margin(),
            slots: vec![0; 2 * half + 1],
            keys: vec![-1; 2 * half + 1],
            values: vec![0.0; 2 * half + 1],
            lengths: vec![0.0; wide + 2],
        }
    }

    #[contraction::contract]
    fn find(
        &mut self,
        rows: &[i32],
        columns: &[i32],
        total: i32,
        factorials: &LogFactorials,
    ) -> Result<f64, String> {
        let log = |count: i32| factorials.of(count);
        if rows.len() <= 1 {
            return Ok(columns.iter().fold(0.0, |value, &sum| value - log(sum)));
        }
        if columns.len() <= 1 {
            return Ok(rows.iter().fold(0.0, |value, &sum| value - log(sum)));
        }
        if let ([first, _], [left, right]) = (rows, columns) {
            let corner = (first + 1).wrapping_mul(left + 1) / (total + 2);
            let beside = first - corner;
            return Ok(-(log(corner) + log(beside) + log(left - corner) + log(right - beside)));
        }
        let mut value = 0.0;
        let (row_count, column_count) = (rows.len() as i32, columns.len() as i32);
        if rows[rows.len() - 1] <= rows[0] + column_count
            && evenly_filled(rows, columns, &mut value, factorials)
            || columns[columns.len() - 1] <= columns[0] + row_count
                && evenly_filled(columns, rows, &mut value, factorials)
        {
            return Ok(-value);
        }
        self.lengths.fill(0.0);
        self.keys.fill(-1);
        let (long, short) = if rows.len() >= columns.len() {
            (rows, columns)
        } else {
            (columns, rows)
        };
        let short_count = short.len();
        let mut long_count = long.len();
        self.rows[1..=long_count].copy_from_slice(long);
        self.columns[1..=short_count].copy_from_slice(short);
        let mut total = total;
        self.set_totals(total, short_count);
        let others = short_count as i32 - 1;
        let radix = self.columns[short_count] + 1;
        let mut row = 1;
        // The half that receives nodes, the half they are taken from, and how many each holds.
        let (mut to, mut from) = (0, self.half);
        let (mut added, mut pending) = (0, 0);
        let mut least = 1e100;
        loop {
            // Every way to fill the row `row`.
            let mut level = 1;
            let rows_after = long_count as i32 - 1;
            {
                let (sum, column) = (self.rows[row], self.columns[1]);
                self.lower[1] = ((f64::from(sum) + 1.0) * f64::from(column + 1)
                    / f64::from(total + rows_after * others + 1)
                    - TOLERANCE) as i32
                    - 1;
                self.choices[1] =
                    ((f64::from(sum) + f64::from(others)) * f64::from(column + rows_after)
                        / f64::from(total + rows_after + others)) as i32
                        - self.lower[1]
                        + 1;
                self.row_left[1] = sum - self.lower[1];
            }
            loop {
                self.choices[level] -= 1;
                if self.choices[level] == 0 {
                    if level == 1 {
                        break;
                    }
                    level -= 1;
                    continue;
                }
                self.lower[level] += 1;
                self.row_left[level] -= 1;
                loop {
                    self.lengths[level] = self.lengths[level - 1] + log(self.lower[level]);
                    if level as i32 >= others {
                        break;
                    }
                    let total = self.total_left[level];
                    let sum = self.row_left[level];
                    level += 1;
                    let after = (short_count - level) as i32;
                    let column = self.columns[level];
                    self.lower[level] = ((f64::from(sum) + 1.0) * f64::from(column + 1)
                        / f64::from(total + rows_after * after + 1)
                        - TOLERANCE) as i32;
                    self.choices[level] = ((f64::from(sum) + f64::from(after))
                        * f64::from(column + rows_after)
                        / f64::from(total + rows_after + after)
                        - f64::from(self.lower[level])
                        + 1.0) as i32;
                    self.row_left[level] = sum - self.lower[level];
                }
                let last = self.row_left[level];
                self.lengths[short_count] = self.lengths[level] + log(last);
                self.lower[short_count] = last;
                let mut length = value + self.lengths[short_count];
                if long_count == 2 {
                    length +=
                        log(self.columns[1] - self.lower[1]) + log(self.columns[2] - self.lower[2]);
                    for column in 3..=short_count {
                        length += log(self.columns[column] - self.lower[column]);
                    }
                    least = smaller(least, length);
                } else if long_count == 3 && short_count == 2 {
                    let rest = total - self.rows[row] + 2;
                    let left = self.columns[1] - self.lower[1];
                    let right = self.columns[2] - self.lower[2];
                    let sum = self.rows[row + 1];
                    let corner = (sum + 1).wrapping_mul(left + 1) / rest;
                    let beside = sum - corner;
                    length += log(corner) + log(beside) + log(left - corner) + log(right - beside);
                    least = smaller(least, length);
                } else {
                    for column in 1..=short_count {
                        self.sorted[column] = (self.columns[column] - self.lower[column]).max(0);
                    }
                    self.sorted[1..=short_count].sort_unstable();
                    let key = self.key(radix, short_count)?;
                    self.push(key, length, to, &mut added)?;
                }
            }
            // The next node whose best completion is not already known.
            loop {
                if pending > 0 {
                    let slot = self.slots[pending + from] + from;
                    pending -= 1;
                    value = self.values[slot];
                    let mut key = std::mem::replace(&mut self.keys[slot], -1);
                    for column in (2..=short_count).rev() {
                        self.columns[column] = key % radix;
                        key /= radix;
                    }
                    self.columns[1] = key;
                    self.set_totals(total, short_count);
                    let rows = &self.rows[row..row + long_count];
                    let columns = &self.columns[1..=short_count];
                    // GNU R compares the first row left with the row numbered `long_count`, which
                    // is not the last one.
                    if self.rows[long_count] <= rows[0] + short_count as i32
                        && evenly_filled(rows, columns, &mut value, factorials)
                        || columns[short_count - 1] <= columns[0] + long_count as i32
                            && evenly_filled(columns, rows, &mut value, factorials)
                    {
                        least = smaller(least, value);
                        continue;
                    }
                    break;
                }
                if long_count > 2 && added > 0 {
                    pending = std::mem::take(&mut added);
                    from = to;
                    to = self.half - to;
                    total -= self.rows[row];
                    row += 1;
                    long_count -= 1;
                    continue;
                }
                return Ok(-least);
            }
        }
    }

    fn set_totals(&mut self, total: i32, columns: usize) {
        let mut left = total;
        for column in 1..=columns {
            left -= self.columns[column];
            self.total_left[column] = left;
        }
    }

    /// The sorted column sums in mixed radix.
    fn key(&self, radix: i32, columns: usize) -> Result<i32, String> {
        let key = self.sorted[1..=columns]
            .iter()
            .fold(0.0, |key, &sum| f64::from(sum) + key * f64::from(radix));
        if key > f64::from(i32::MAX) {
            return Err(format!(
                "FEXACT[f3xact()] error: hash key {} > INT_MAX, kyy={radix}, it[i (= nco = {})]= {}.\nRather set 'simulate.p.value=TRUE'\n",
                numeric::c_format::c_general(key, 0, false),
                columns + 1,
                self.sorted[columns + 1]
            ));
        }
        Ok(key as i32)
    }

    /// Keeps the shortest `value` that reaches the node `key`, in the half that starts at `to`.
    fn push(&mut self, key: i32, value: f64, to: usize, added: &mut usize) -> Result<(), String> {
        let home = key as usize % self.half + 1;
        for place in (home..=self.half).chain(1..home) {
            let slot = to + place;
            if self.keys[slot] < 0 {
                self.keys[slot] = key;
                self.values[slot] = value;
                *added += 1;
                self.slots[*added + to] = place;
                return Ok(());
            }
            if self.keys[slot] == key {
                self.values[slot] = value.min(self.values[slot]);
                return Ok(());
            }
        }
        // GNU R names the slot after the last one it tried.
        let slot = to + home;
        Err(format!(
            "FEXACT error 30.  Stack length exceeded in f3xact,\n  (ldst={}, key={key}, ipn={home}, itp={home}, ist[ii={slot}]={}).\nIncrease workspace or consider using 'simulate.p.value=TRUE'",
            self.half, self.keys[slot]
        ))
    }
}

fn smaller(least: f64, value: f64) -> f64 {
    if least > value { value } else { least }
}

/// Whether spreading every column evenly over the rows gives a table with these margins, whose
/// length is then added to `value` (GNU R's `f10act`).
#[contraction::contract]
fn evenly_filled(
    rows: &[i32],
    columns: &[i32],
    value: &mut f64,
    factorials: &LogFactorials,
) -> bool {
    let row_count = rows.len();
    let count = row_count as i32;
    // How many columns have a remainder larger than each number.
    let mut larger = vec![0; row_count];
    let mut quotients = 0;
    for &sum in columns {
        quotients += sum / count;
        let remainder = sum % count;
        if remainder != 0 {
            larger[remainder as usize - 1] += 1;
        }
    }
    for index in (0..row_count.saturating_sub(2)).rev() {
        larger[index] += larger[index + 1];
    }
    let mut spare = 0;
    for row in (2..=row_count).rev() {
        spare += quotients + larger[row_count - row] - rows[row - 1];
        if spare < 0 {
            return false;
        }
    }
    for &sum in columns {
        let (quotient, remainder) = (sum / count, sum % count);
        *value += f64::from(remainder) * factorials.of(quotient + 1)
            + f64::from(count - remainder) * factorials.of(quotient);
    }
    true
}

/// The search for the shortest path through the tables with given margins (GNU R's `f4xact`):
/// it fills one cell after another as far as its row and its column allow.
struct ShortestPath {
    /// The row sums and the column sums that are left at each depth.
    rows: Vec<i32>,
    columns: Vec<i32>,
    depths: Vec<Depth>,
}

#[derive(Clone, Copy, Default)]
struct Depth {
    /// The row or column chosen, and the last one to choose.
    chosen: usize,
    last: usize,
    by_row: bool,
    row_count: usize,
    column_count: usize,
    length: f64,
}

impl ShortestPath {
    fn new(depths: usize, wide: usize) -> ShortestPath {
        ShortestPath {
            rows: vec![0; (depths + 2) * (wide + 1)],
            columns: vec![0; (depths + 2) * (wide + 1)],
            depths: vec![Depth::default(); depths + 2],
        }
    }

    /// The shortest path less `offset`, which is the length the search starts from.
    fn find(
        &mut self,
        rows: &[i32],
        columns: &[i32],
        offset: f64,
        factorials: &LogFactorials,
    ) -> f64 {
        let log = |count: i32| factorials.of(count);
        if rows.len() == 1 {
            return columns.iter().fold(0.0, |value, &sum| value - log(sum));
        }
        if columns.len() == 1 {
            return rows.iter().fold(0.0, |value, &sum| value - log(sum));
        }
        if let ([_, row], [_, column]) = (rows, columns) {
            return if row <= column {
                -(log(*row) + log(*column) + log(column - row))
            } else {
                -(log(*column) + log(*row) + log(row - column))
            };
        }
        let (height, width) = (rows.len(), columns.len());
        for (slot, &sum) in self.rows[height..].iter_mut().zip(rows.iter().rev()) {
            *slot = sum;
        }
        for (slot, &sum) in self.columns[width..].iter_mut().zip(columns.iter().rev()) {
            *slot = sum;
        }
        let (mut row_count, mut column_count) = (height, width);
        let mut depth = 1;
        self.depths[1] = Depth {
            row_count,
            column_count,
            ..Depth::default()
        };
        let mut length = 0.0;
        let mut most = 0.0;
        'descend: loop {
            let (row, column) = (self.rows[depth * height], self.columns[depth * width]);
            let (last, mut by_row) = if row > column {
                if row_count >= column_count {
                    (column_count - 1, false)
                } else {
                    (row_count, true)
                }
            } else if row < column {
                if row_count <= column_count {
                    (row_count - 1, true)
                } else {
                    (column_count, false)
                }
            } else if row_count <= column_count {
                (row_count - 1, true)
            } else {
                (column_count - 1, false)
            };
            let mut chosen = 1;
            loop {
                let (at_row, at_column) = if by_row { (chosen, 1) } else { (1, chosen) };
                let (here, below) = (depth * height, (depth + 1) * height);
                let (beside, after) = (depth * width, (depth + 1) * width);
                let row = self.rows[here + at_row - 1];
                let column = self.columns[beside + at_column - 1];
                length += log(row.min(column));
                if row <= column {
                    row_count -= 1;
                    remove(&mut self.rows, here, below, at_row, row_count);
                }
                if row >= column {
                    column_count -= 1;
                    remove(&mut self.columns, beside, after, at_column, column_count);
                }
                if row > column {
                    reduce(&mut self.rows, here, below, row - column, at_row, row_count);
                } else if row < column {
                    reduce(
                        &mut self.columns,
                        beside,
                        after,
                        column - row,
                        at_column,
                        column_count,
                    );
                }
                if row_count != 1 && column_count != 1 {
                    let entry = &mut self.depths[depth];
                    (entry.chosen, entry.last, entry.by_row) = (chosen, last, by_row);
                    depth += 1;
                    let entry = &mut self.depths[depth];
                    entry.row_count = row_count;
                    entry.column_count = column_count;
                    entry.length = length;
                    continue 'descend;
                }
                let rest = if row_count == 1 {
                    &self.columns[after..after + column_count]
                } else {
                    &self.rows[below..below + row_count]
                };
                for &sum in rest {
                    length += log(sum);
                }
                if length > most {
                    most = length;
                    if offset - most <= TOLERANCE {
                        return -offset;
                    }
                }
                // Back to the deepest row or column that differs from the one chosen before it.
                // `last` keeps the deepest value, as GNU R's variable does.
                loop {
                    depth -= 1;
                    if depth == 0 {
                        let shortest = offset - most;
                        return if shortest - most <= TOLERANCE {
                            -offset
                        } else {
                            shortest - offset
                        };
                    }
                    let entry = self.depths[depth];
                    let sums = if entry.by_row {
                        &self.rows[depth * height..]
                    } else {
                        &self.columns[depth * width..]
                    };
                    let next = (entry.chosen + 1..=entry.last)
                        .find(|&index| sums[index - 1] < sums[index - 2]);
                    if let Some(next) = next {
                        chosen = next;
                        by_row = entry.by_row;
                        row_count = entry.row_count;
                        column_count = entry.column_count;
                        length = entry.length;
                        break;
                    }
                }
            }
        }
    }
}

/// Copies the `kept + 1` sums at `from` to `to` without the one numbered `without` from one
/// (GNU R's `f11act`).
fn remove(sums: &mut [i32], from: usize, to: usize, without: usize, kept: usize) {
    sums.copy_within(from..from + without - 1, to);
    sums.copy_within(from + without..from + kept + 1, to + without - 1);
}

/// Copies the `count` descending sums at `from` to `to` with the one numbered `index` from one
/// reduced to `sum`, which moves back to where it belongs (GNU R's `f8xact`).
fn reduce(sums: &mut [i32], from: usize, to: usize, sum: i32, index: usize, count: usize) {
    sums.copy_within(from..from + count, to);
    let mut place = index;
    while place < count && sum < sums[from + place] {
        sums[to + place - 1] = sums[from + place];
        place += 1;
    }
    sums[to + place - 1] = sum;
}
