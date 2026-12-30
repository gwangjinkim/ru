//! Splitting element loops over the machine's cores.
//!
//! Only loops whose elements do not depend on each other run here, so the result holds the same
//! bits whatever the number of threads. The threads live for one call: a persistent pool would
//! not survive the `fork` that R's `parallel` package makes, and starting a thread costs a few
//! tens of microseconds, which [`split`]'s callers cover with their smallest size. Workers block
//! every signal, so R's handlers keep running on the main thread alone.
//!
//! `RU_THREADS` sets the number of threads, 1 turning them off. Otherwise it is the number of
//! cores, or less where `OMP_THREAD_LIMIT` or `OMP_NUM_THREADS` asks for less. A forked child
//! runs on one thread, as its parent already spread the work over processes.

use std::sync::{
    OnceLock,
    atomic::{AtomicUsize, Ordering},
};

/// The fewest elements of a loop as cheap as one addition that are worth splitting.
/// `RU_THREADS_SMALLEST` replaces every such number, so that tests can split short loops.
pub fn cheap() -> usize {
    smallest(400_000)
}

/// The same for a loop of several nanoseconds per element, such as `exp`.
pub fn costly() -> usize {
    smallest(50_000)
}

fn smallest(usual: usize) -> usize {
    static ASKED: OnceLock<Option<usize>> = OnceLock::new();
    ASKED
        .get_or_init(|| {
            std::env::var("RU_THREADS_SMALLEST")
                .ok()
                .and_then(|value| value.parse().ok())
        })
        .unwrap_or(usual)
}

static LIMIT: OnceLock<(usize, u32)> = OnceLock::new();

/// How many threads a loop may use, this one included.
pub fn available() -> usize {
    let &(limit, owner) = LIMIT.get_or_init(|| {
        let read = |name: &str| {
            std::env::var(name)
                .ok()
                .and_then(|value| value.trim().parse::<usize>().ok())
                .filter(|&count| count > 0)
        };
        let cores = std::thread::available_parallelism().map_or(1, std::num::NonZero::get);
        let limit = read("RU_THREADS").unwrap_or_else(|| {
            [read("OMP_THREAD_LIMIT"), read("OMP_NUM_THREADS")]
                .into_iter()
                .flatten()
                .fold(cores, usize::min)
        });
        (limit.min(64), std::process::id())
    });
    if limit > 1 && std::process::id() != owner {
        return 1;
    }
    limit
}

/// Runs `work` on this thread and on `count - 1` others until each returns.
pub fn on_each(count: usize, work: impl Fn() + Sync) {
    if count <= 1 {
        return work();
    }
    let blocked = SignalsBlocked::new();
    std::thread::scope(|scope| {
        for _ in 1..count {
            // Without a thread to be had, this one does the work of all.
            let _ = std::thread::Builder::new()
                .stack_size(256 << 10)
                .spawn_scoped(scope, &work);
        }
        drop(blocked);
        work();
    });
}

/// Calls `work(index)` once for every index below `count`, in no particular order.
pub fn for_each(count: usize, work: impl Fn(usize) + Sync) {
    let next = AtomicUsize::new(0);
    on_each(available().min(count), || {
        loop {
            let index = next.fetch_add(1, Ordering::Relaxed);
            if index >= count {
                return;
            }
            work(index);
        }
    });
}

/// Cuts `output` into pieces and calls `work(start, piece)` for each, `start` being the piece's
/// place in `output`. Returns whether any call returned true. A slice shorter than `smallest`
/// is one piece.
pub fn split<T: Send>(
    output: &mut [T],
    smallest: usize,
    work: impl Fn(usize, &mut [T]) -> bool + Sync,
) -> bool {
    let count = output.len();
    let threads = if count < smallest { 1 } else { available() };
    if threads == 1 || count == 0 {
        return work(0, output);
    }
    // More pieces than threads, so that one held up by another process does not hold up all.
    let size = count.div_ceil(threads * 4);
    let size = size.next_multiple_of(smallest.clamp(1, 4096));
    let pieces: Vec<_> = output
        .chunks_mut(size)
        .enumerate()
        .map(|(index, piece)| std::sync::Mutex::new(Some((index * size, piece))))
        .collect();
    let found = std::sync::atomic::AtomicBool::new(false);
    for_each(pieces.len(), |index| {
        let piece = pieces[index].lock().ok().and_then(|mut slot| slot.take());
        if let Some((start, piece)) = piece
            && work(start, piece)
        {
            found.store(true, Ordering::Relaxed);
        }
    });
    found.into_inner()
}

/// Writes a zero into every page of zeroed memory that is about to be read and written in no
/// order. The system maps a page that is read first to a shared page of zeros, and replacing
/// that one at the first write interrupts every core that runs a thread of the process.
pub fn claim_zeroed(items: &mut [u64]) {
    for item in items.iter_mut().step_by(4096 / size_of::<u64>()) {
        // SAFETY: a plain write to a borrowed item, volatile so that it is not optimized out.
        unsafe { std::ptr::write_volatile(item, 0) };
    }
}

/// Asks the processor to bring `items[index]` into its cache.
#[inline(always)]
pub fn fetch<T>(items: &[T], index: usize) {
    #[cfg(target_arch = "x86_64")]
    if index < items.len() {
        // SAFETY: the place is in the slice, and SSE is part of the architecture.
        unsafe {
            use std::arch::x86_64::{_MM_HINT_T0, _mm_prefetch};
            _mm_prefetch::<_MM_HINT_T0>(items.as_ptr().add(index).cast());
        }
    }
    #[cfg(not(target_arch = "x86_64"))]
    let _ = (items, index);
}

/// Blocks every signal of this thread until dropped; threads started meanwhile inherit that.
struct SignalsBlocked {
    #[cfg(unix)]
    before: libc::sigset_t,
}

impl SignalsBlocked {
    fn new() -> SignalsBlocked {
        #[cfg(unix)]
        // SAFETY: both sets are plain memory that the calls fill.
        unsafe {
            let mut all = std::mem::zeroed();
            let mut before = std::mem::zeroed();
            libc::sigfillset(&mut all);
            libc::pthread_sigmask(libc::SIG_SETMASK, &all, &mut before);
            SignalsBlocked { before }
        }
        #[cfg(not(unix))]
        SignalsBlocked {}
    }
}

impl Drop for SignalsBlocked {
    fn drop(&mut self) {
        #[cfg(unix)]
        // SAFETY: `before` is the mask `new` read.
        unsafe {
            libc::pthread_sigmask(libc::SIG_SETMASK, &self.before, std::ptr::null_mut());
        }
    }
}
