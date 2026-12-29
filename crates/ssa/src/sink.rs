//! Moves stores into the frame's register window off the path that runs.
//!
//! The front end keeps the window as the interpreter would leave it after every instruction, so
//! that execution can leave at any of them. Most of those stores are overwritten a few
//! instructions later, and only the rare paths that leave in between read them. This pass follows
//! straight runs of blocks. A store that the run overwrites before anything on the run reads it is
//! taken out and made on every branch that leaves the run in between instead.

use {
    super::{
        Block, BlockData, Definition, Function, Inst, List, Load, MemFlagsData, Op, Region, Value,
    },
    rustc_hash::{FxHashMap, FxHashSet},
    smallvec::SmallVec,
};

/// How many blocks a walk from a join back to the run looks at before it gives up.
const MOST_BLOCKS: usize = 64;

/// A cell of the window: the address and the offset.
type Cell = (Value, i32);

/// A store on the run that nothing has read yet.
#[derive(Clone, Copy)]
struct Pending {
    cell: Cell,
    inst: Inst,
    value: Value,
    /// Where on the run the store is.
    at: usize,
    /// The first branch off the run after the store.
    branches: usize,
    /// Whether another path has joined the run since, so that the cell may hold another value.
    joined: bool,
    /// Whether the store only clears a value nobody will read, so no path needs it.
    clears: bool,
}

/// A branch that leaves the run.
#[derive(Clone, Copy)]
struct Branch {
    inst: Inst,
    edge: u8,
}

#[derive(Default)]
struct Sink {
    predecessors: Vec<SmallVec<[Block; 4]>>,
    removed: FxHashSet<Inst>,
    /// The stores each branch off a run now makes, in order.
    moved: Vec<(Branch, SmallVec<[Pending; 4]>)>,
    moved_at: FxHashMap<(Inst, u8), usize>,
}

impl Function {
    /// Applies the pass described in the [module documentation](self).
    pub fn sink_window_stores(&mut self) {
        let order = self.reverse_postorder();
        let mut sink = Sink::default();
        sink.predecessors.resize(self.blocks.len(), SmallVec::new());
        for &block in &order {
            for target in self.successors(block) {
                if let Some(list) = sink.predecessors.get_mut(target.index()) {
                    list.push(block);
                }
            }
        }
        let mut followed = vec![false; self.blocks.len()];
        for &block in &order {
            let index = block.index();
            if followed.get(index) == Some(&false)
                && self.blocks.get(index).is_some_and(|data| !data.cold)
            {
                sink.follow(self, block, &mut followed);
            }
        }
        for data in &mut self.blocks {
            data.insts.retain(|inst| !sink.removed.contains(inst));
        }
        for (branch, stores) in std::mem::take(&mut sink.moved) {
            self.store_on_branch(branch, &stores);
        }
    }

    /// Puts a block that makes `stores` between `branch` and its target.
    fn store_on_branch(&mut self, branch: Branch, stores: &[Pending]) {
        let Some((_, target, args)) = self
            .targets(branch.inst)
            .into_iter()
            .find(|&(edge, ..)| edge == branch.edge)
        else {
            return;
        };
        let block = Block(self.blocks.len() as u32);
        let mut insts = Vec::with_capacity(stores.len() + 1);
        for store in stores {
            let (address, offset) = store.cell;
            let flags = MemFlagsData::trusted().within(Region::Window);
            insts.push(self.add(block, Op::Store(false, flags, store.value, address, offset)));
        }
        let jump = self.add(block, Op::Jump(target, args));
        insts.push(jump);
        if let Some(args) = self.variable_args.remove(&(branch.inst, branch.edge)) {
            self.variable_args.insert((jump, 0), args);
        }
        self.blocks.push(BlockData {
            insts,
            cold: true,
            ..BlockData::default()
        });
        let none = List { start: 0, len: 0 };
        match self.ops.get_mut(branch.inst.index()) {
            Some(Op::Brif(_, then, then_args, otherwise, otherwise_args)) => {
                let (target, args) = if branch.edge == 0 {
                    (then, then_args)
                } else {
                    (otherwise, otherwise_args)
                };
                (*target, *args) = (block, none);
            }
            Some(Op::Guard(_, _, exit, args)) => (*exit, *args) = (block, none),
            _ => {}
        }
    }

    /// Adds an instruction without results that belongs to `block`.
    fn add(&mut self, block: Block, op: Op) -> Inst {
        let inst = Inst(self.ops.len() as u32);
        self.ops.push(op);
        self.result_lists.push(List { start: 0, len: 0 });
        self.owners.push(block);
        inst
    }

    fn result(&self, inst: Inst) -> Option<Value> {
        let results = *self.result_lists.get(inst.index())?;
        self.list(results).first().copied()
    }
}

impl Sink {
    fn follow(&mut self, function: &mut Function, start: Block, followed: &mut [bool]) {
        let mut places: FxHashMap<Block, usize> = FxHashMap::default();
        let mut pending: Vec<Pending> = Vec::new();
        let mut branches: Vec<Branch> = Vec::new();
        let mut block = start;
        loop {
            let at = places.len();
            places.insert(block, at);
            if let Some(followed) = followed.get_mut(block.index()) {
                *followed = true;
            }
            let count = function
                .blocks
                .get(block.index())
                .map_or(0, |data| data.insts.len());
            for index in 0..count {
                let Some(&inst) = function
                    .blocks
                    .get(block.index())
                    .and_then(|data| data.insts.get(index))
                else {
                    break;
                };
                self.visit(function, inst, at, &mut pending, &branches);
            }
            let Some((next, left)) = self.next(function, block) else {
                return;
            };
            if followed.get(next.index()) != Some(&false)
                || function
                    .blocks
                    .get(next.index())
                    .is_none_or(|data| data.cold)
            {
                return;
            }
            branches.extend(left);
            // Other paths may join here. Each must have left the run, and a store it left
            // before is not on it.
            if self
                .predecessors
                .get(next.index())
                .map_or(0, |list| list.len())
                > 1
            {
                let Some(earliest) = self.earliest_departure(function, next, block, &places) else {
                    return;
                };
                pending.retain(|store| store.at <= earliest);
                for store in &mut pending {
                    store.joined = true;
                }
            }
            block = next;
        }
    }

    fn visit(
        &mut self,
        function: &mut Function,
        inst: Inst,
        at: usize,
        pending: &mut Vec<Pending>,
        branches: &[Branch],
    ) {
        match function.ops.get(inst.index()) {
            Some(&Op::Store(narrow, flags, value, address, offset))
                if flags.region == Region::Window =>
            {
                let cell = (function.resolve(address), offset);
                if let Some(index) = pending.iter().position(|store| store.cell == cell) {
                    let store = pending.swap_remove(index);
                    if !narrow {
                        self.move_store(store, branches);
                    }
                }
                if !narrow {
                    pending.push(Pending {
                        cell,
                        inst,
                        value,
                        at,
                        branches: branches.len(),
                        joined: false,
                        clears: flags.clears,
                    });
                }
            }
            Some(&Op::Load(load, ty, flags, address, offset)) if flags.region == Region::Window => {
                let cell = (function.resolve(address), offset);
                let Some(index) = pending.iter().position(|store| store.cell == cell) else {
                    return;
                };
                let Some(&store) = pending.get(index) else {
                    return;
                };
                let held = function.resolve(store.value);
                let same = load == Load::Full
                    && function
                        .values
                        .get(held.index())
                        .is_some_and(|value| value.ty == ty);
                match function.result(inst) {
                    Some(result) if same && !store.joined => {
                        if let Some(value) = function.values.get_mut(result.index()) {
                            value.definition = Definition::Alias(held);
                        }
                        self.removed.insert(inst);
                    }
                    _ => {
                        pending.swap_remove(index);
                    }
                }
            }
            Some(Op::Call(..) | Op::CallIndirect(..) | Op::Return(_)) => pending.clear(),
            _ => {}
        }
    }

    fn move_store(&mut self, store: Pending, branches: &[Branch]) {
        self.removed.insert(store.inst);
        if store.clears {
            return;
        }
        for &branch in branches.get(store.branches..).unwrap_or(&[]) {
            let index = *self
                .moved_at
                .entry((branch.inst, branch.edge))
                .or_insert_with(|| {
                    self.moved.push((branch, SmallVec::new()));
                    self.moved.len() - 1
                });
            if let Some((_, stores)) = self.moved.get_mut(index) {
                stores.push(store);
            }
        }
    }

    /// The block the run goes on in after `block`, and the branch that leaves the run there.
    fn next(&self, function: &Function, block: Block) -> Option<(Block, Option<Branch>)> {
        let &inst = function.blocks.get(block.index())?.insts.last()?;
        let off = |edge| Some(Branch { inst, edge });
        match *function.ops.get(inst.index())? {
            Op::Jump(target, _) => Some((target, None)),
            Op::Guard(_, next, exit, _) if next != exit => Some((next, off(1))),
            Op::Brif(_, then, _, otherwise, _) if then != otherwise => {
                let cold = |block: Block| {
                    function
                        .blocks
                        .get(block.index())
                        .is_some_and(|data| data.cold)
                };
                let joins = |block: Block| {
                    self.predecessors
                        .get(block.index())
                        .is_some_and(|list| list.len() > 1)
                };
                let then_leaves = match (cold(then), cold(otherwise)) {
                    (true, false) => true,
                    (false, true) => false,
                    // One side of a check that rejoins the other is a detour.
                    _ => match (joins(then), joins(otherwise)) {
                        (false, true) => true,
                        (true, false) => false,
                        _ => return None,
                    },
                };
                Some(if then_leaves {
                    (otherwise, off(0))
                } else {
                    (then, off(1))
                })
            }
            _ => None,
        }
    }

    /// The first place on the run where a path that joins it in `join` left it, or `None` when
    /// a path may come from elsewhere. `from` is the block of the run before `join`.
    fn earliest_departure(
        &self,
        function: &Function,
        join: Block,
        from: Block,
        places: &FxHashMap<Block, usize>,
    ) -> Option<usize> {
        let mut earliest = usize::MAX;
        let mut seen: FxHashSet<Block> = FxHashSet::default();
        let mut work: SmallVec<[Block; 16]> = SmallVec::new();
        // The run's own edge is one of the predecessors, and a second edge from `from` is a
        // path that left there.
        let mut skipped = false;
        for &block in self.predecessors.get(join.index())? {
            if block == from && !skipped {
                skipped = true;
            } else {
                work.push(block);
            }
        }
        while let Some(block) = work.pop() {
            if let Some(&place) = places.get(&block) {
                earliest = earliest.min(place);
                continue;
            }
            if block == join || Some(block) == function.entry {
                return None;
            }
            if !seen.insert(block) {
                continue;
            }
            if seen.len() > MOST_BLOCKS {
                return None;
            }
            work.extend(self.predecessors.get(block.index())?.iter().copied());
        }
        Some(earliest)
    }
}
