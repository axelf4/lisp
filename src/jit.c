/** Tracing just-in-time compiler.
 *
 * > Programs spend most of their runtime in a few hot loops.
 *
 * --- The tracing JIT hypothesis
 *
 * Consider the following loop bytecode control flow graph:
 *
 *      BC ┌───┬┄┄┄⇢┌─┐ Root trace
 *     ┏━━🭬└─┰─┘    │ │
 *     ┃   🯐🯑🭭🯒🯓←──┐│ │Guard
 *     ┃ ┏━🯒🯓 🯐🯑─┐ └┤>├──┐
 *     ┃┌🭭─┐ 🯠 ┌─↓┐ │ │ ┌↓┐ Side trace
 *     ┃└─┰┘   └┬─┘ │ │ │ │
 *     ┃  ┗━━┱──┘   │ │ │ │
 *     ┃   ┌─🭭─┐  ┌→│ │ │ │
 *     ┃   └┰──┘  │ └┬┘ └┬┘
 *     ┗━━━━┛     └──┴───┘
 *
 * Tracing starts when the loop header (@ref FHDR of the recursive
 * function) hotcount exceeds a threshold. Instructions are recorded
 * into an intermediate representation (IR) prior to being executed.
 * Conditional jumps only *guard* that the condition stays the same.
 * Upon reaching the start again, the root trace is assembled;
 * subsequent iterations run it instead.
 *
 * Guard failure, e.g., due to another branch being taken, leads to a
 * *side-exit*, resuming execution in the interpreter. Computations
 * performed hitherto are transferred to the VM stack according to the
 * preceding #Snapshot, to continue where the trace left off. If an
 * exit itself gets hot then it in turn is traced, possibly patching
 * it to henceforth jump to a *side trace*, forming a *trace tree*.
 *
 * The IR is in Static Single-Assignment (SSA)-form. As a trace is a
 * linear basic block, nodes are stored in an array and referenced by
 * index. Registers are allocated via reverse linear-scan while
 * assembling back-to-front: In the absence of branches, live
 * intervals of virtuals range simply from last use to definition.
 *
 * @see GAL, Andreas, et al. Trace-based just-in-time type
 *      specialization for dynamic languages. ACM Sigplan Notices,
 *      2009, 44.6: 465-478.
 */

#include <stdckdint.h>
#include <stdio.h>
#include <assert.h>
#include <unwind.h>
#include "vm.h"
#include "asm.h"
#include "lisp_tracepoint.h"

#define IR_BIAS 0x8000
#define REF_BP IR_BIAS ///< Virtual representing #LispCtx.bp.
#define REF_FIRST (IR_BIAS + 1)
#define IS_VAR(ref) ((Ref) (ref) >= IR_BIAS)
#define IR_GET(state, ref) (state)->trace[(Ref) (ref) - IR_BIAS + MAX_CONSTS]
#define HAS_REG(x) (!((x).reg & REG_NONE))
#define ckd_addassign(r, b) ckd_add(r, *(r), b)

#define MAX_CONSTS UINT8_MAX
#define MAX_TRACE_LEN 512
#define MAX_SNAPSHOTS 64
#define MAX_SNAPSHOT_ENTRIES UINT8_MAX
#define MAX_CHILD 100 ///< Maximum number of side traces per root trace.
#define TRACE_ATTEMPTS 4 ///< Number of times to try to compile a trace.
#define SIDE_TRACE_THRESHOLD 5

#define REF_TYPE_SHIFT 16
#define IR_TYPE 0x1f
#define IR_GUARD 0x20 ///< Type-check result.
#define IR_EFFECTFUL 0x40
#define IR_MARK 0x80 ///< Multi-purpose flag.
#define REG_NONE 0x80 ///< Spilled or unallocated register flag.

#define REG_LISP_CTX r15
/** Initial set of allocatable registers. */
#if PRESERVE_FRAME_POINTER
#define REG_ALL (((1 << NUM_REGS) - 1) & ~(1 << rsp | 1 << rbp | 1 << REG_LISP_CTX))
#else
#define REG_ALL (((1 << NUM_REGS) - 1) & ~(1 << rsp | 1 << REG_LISP_CTX))
#endif
#define ASM_HIWATER 64 ///< Max number of bytes assembled between overflow checks.

#define DW_EH_PE_absptr 0
#define DW_EH_PE_udata4 0x03
#define DW_EH_PE_pcrel 0x10
#define RA 16 ///< DWARF Return Address register number.

typedef uint16_t Ref; ///< Reference to a virtual or constant of a trace.
typedef uint32_t IrRef, RegSet;
static_assert(NUM_REGS <= CHAR_BIT * sizeof(RegSet));

enum { TY_ANY = LISP_INTEGER + 1, TY_RET_ADDR };

enum SsaOp : uint8_t {
	// Comparisons are ordered such that flipping the LSB inverts them
	IR_LT, IR_GE, IR_LE, IR_GT,
	IR_EQ, IR_NEQ,
	IR_CALL, ///< Call C function.
	IR_CALLARG, ///< Argument for #IR_CALL.
	IR_RET,
	IR_LOOP,
	IR_PHI,
	IR_SLOAD, ///< Load stack slot.
	IR_GLOAD, ///< Load global.
	IR_ULOAD, ///< Load upvalue.
	IR_PLOAD, ///< Load from parent trace.

	IR_NEG, IR_ADD, IR_SUB,
	IR_CAR, IR_CDR,

	IR_NUM_OPS
};

union Node {
	struct {
		enum SsaOp op;
		uint8_t ty; ///< Type of the result (superset of @ref LispType).
		Ref /** Operand 1*/ a, /** Operand 2 */ b;
		union {
			Ref prev;
			struct {
				uint8_t reg, ///< The allocated register.
					spill_slot; ///< 1-based spill slot index.
			};
		};
	};
	LispObject v; ///< Object constant.
};

/** Snapshot stack slot entry. */
struct SnapshotEntry {
	Ref ref; ///< The content to write.
	uint8_t ty,
		slot; ///< The stack slot to restore.
};

/** Patchpoint header for on-stack replacement. */
struct Snapshot {
	Ref beg; ///< One past the last virtual recorded at time of capture.
	uint8_t offset, ///< Offset into @ref JitState::stack_entries.
		num_entries, ///< Length of list of stack slots to restore.
		base_offset,
		hotcount;
	struct LispRef pc; ///< Instruction pointer after this point.
};
#define FOR_SNAPSHOT_ENTRIES(snapshot, entries, entry) \
	for (struct SnapshotEntry *entry = (entries) + (snapshot)->offset, \
				*_end = entry + (snapshot)->num_entries; entry < _end; ++entry)

enum TraceLink {
	TRACE_LINK_LOOP, ///< Loop to itself.
	TRACE_LINK_ROOT, ///< Jump to root trace @ref JitState::link.
	TRACE_LINK_INTERPR, ///< Fallback to interpreter.
	TRACE_LINK_UPREC, ///< Up-recursion.
};

struct LispTrace {
	void (*f)(); ///< Machine code entry point.
	uint16_t len;
	uint8_t num_consts, num_snapshots, num_spill_slots, num_children;
	uint32_t mcode_size,
		mcode_tail; ///< Offset from #f to end of machine code block.
	struct Instruction *start_pc; ///< Starting PC if root trace.
	struct LispTrace *next, ///< Side trace list.
		*root;
	alignas(union Node) char data[];
};

/** Closure JIT penalty FIFO-cache slot. */
struct Penalty {
	struct Instruction *pc;
	unsigned char value;
};

/** In-progress trace recording. */
struct JitState {
	Ref end;
	uint8_t num_consts, num_snapshots, num_stack_entries,
		max_slot, base_offset, side_exit_num;
	bool need_snapshot, is_aborted;
	IrRef *bp, ///< Pointer into @ref #slots at the current frame offset.
		slots[MAX_FRAME]; ///< Array of IR references for each VM register.
	Ref chain[IR_NUM_OPS];

	struct LispTrace *parent, *link;
	struct Instruction *pc,
		*start_pc;

	struct Assembler as;
	uint16_t num_traces; ///< Length of #LispCtx::traces.
	unsigned char next_penalty_slot;
	struct Penalty penalties[32];

	struct Snapshot snapshots[MAX_SNAPSHOTS];
	/// Backing storage for snapshot data.
	struct SnapshotEntry stack_entries[MAX_SNAPSHOT_ENTRIES];
	union Node trace[MAX_CONSTS + MAX_TRACE_LEN];
};

struct JitState *jit_new() { return calloc(1, sizeof(struct JitState)); }
void jit_free(struct JitState *state) { free(state); }

void jit_init(struct JitState *state, struct Instruction *pc) {
	memset(state, 0, offsetof(struct JitState, pc));
	state->end = REF_FIRST;
	state->bp = state->slots;
	state->need_snapshot = true;
	state->start_pc = pc;
}

/** Abort recording asynchronously, due to NYI (not yet implemented). */
[[gnu::cold]] static void nyi(struct JitState *state) { state->is_aborted = true; }

static void take_snapshot(struct JitState *state) {
	if (!state->need_snapshot) return;
	state->need_snapshot = false;
	uint8_t max_slot = state->base_offset + state->max_slot;
	if (state->num_snapshots >= MAX_SNAPSHOTS / 2
		|| state->num_stack_entries + max_slot >= MAX_SNAPSHOT_ENTRIES)
		nyi(state); // Too many snapshots
	struct Snapshot *snapshot = state->snapshots + state->num_snapshots++;
	*snapshot = (struct Snapshot)
		{ .beg = state->end, .offset = state->num_stack_entries,
		  .base_offset = state->base_offset, .pc = GC_COMPRESS(state->pc - 1) };
	for (unsigned i = 0; i <= max_slot; ++i) {
		IrRef ref = state->slots[i];
		if (!ref) continue;
		union Node x = IR_GET(state, ref);
		// Skip unmodified SLOADs
		if (IS_VAR(ref) && x.op == IR_SLOAD && x.a == i) continue;
		state->stack_entries[state->num_stack_entries++] = (struct SnapshotEntry)
			{ .ref = ref, .ty = ref >> REF_TYPE_SHIFT & IR_TYPE, .slot = i };
		++snapshot->num_entries;
	}
}

static IrRef emit_const(struct JitState *state, uint8_t ty, uintptr_t x) {
	Ref i = IR_BIAS;
	while (i-- > IR_BIAS - state->num_consts)
		if (LISP_EQ(IR_GET(state, i).v, x)) goto out;
	if (++state->num_consts >= MAX_CONSTS) { nyi(state); return 0; }
	IR_GET(state, i).v = x;
out: return ty << REF_TYPE_SHIFT | i;
}

static IrRef emit(struct JitState *state, union Node x) {
	if (state->end >= IR_BIAS + MAX_TRACE_LEN) { nyi(state); return 0; }
	x.prev = state->chain[x.op];
	Ref ref = state->chain[x.op] = state->end++;
	IR_GET(state, ref) = x;
	return x.ty << REF_TYPE_SHIFT | ref;
}

static bool cmp(int32_t a, enum SsaOp op, int32_t b) {
	switch (op) {
	case IR_LT: return a < b;
	case IR_GE: return a >= b;
	case IR_LE: return a <= b;
	case IR_GT: return a > b;
	default: unreachable();
	}
}

/** Normalizes a commutative instruction. */
static union Node comm_swap(union Node x) {
	// Swap lower refs (constants in particular) to the right
	if (x.a < x.b) { Ref tmp = x.a; x.a = x.b; x.b = tmp; }
	return x;
}

/** Emits @a x after peephole optimizations and CSE. */
static IrRef emit_opt(struct JitState *state, union Node x) {
	/** Drop if true, otherwise fail. */
#define CONDFOLD(cond) do { if (!(cond)) nyi(state); return 0; } while (0)
	/** Constant folding. (Assumes x.b is constant.) */
#define KFOLD(expr) while (!IS_VAR(x.a)) { \
		uint32_t a = IR_GET(state, x.a).v, b [[maybe_unused]] = IR_GET(state, x.b).v; \
		return emit_const(state, LISP_INTEGER, expr); }

	switch (x.op) {
	case IR_SLOAD: return state->slots[x.a];
	case IR_EQ: case IR_NEQ:
		if (x.a == x.b) CONDFOLD(x.op == IR_EQ);
		x = comm_swap(x);
		if (!IS_VAR(x.a)) CONDFOLD(x.op != IR_EQ);
		break;
	case IR_LT: case IR_GE: case IR_LE: case IR_GT:
		if (x.a == x.b) CONDFOLD(/* inclusive? */ (x.op >> 1 & x.op) & 1);
		if (x.a < x.b) x = (union Node) {{ x.op ^ 0b11, x.ty, x.b, x.a, {} }};
		if (!IS_VAR(x.a))
			CONDFOLD(cmp(IR_GET(state, x.a).v, x.op, IR_GET(state, x.b).v));
		break;
	case IR_GLOAD: case IR_ULOAD: break; // Forward loads of globals/upvalues
	default: goto out_no_cse;

	case IR_NEG: KFOLD(-a); break;
	case IR_ADD:
		x = comm_swap(x);
		if (LISP_EQ(IR_GET(state, x.b).v, TAG_SMI(0))) return x.a;
		KFOLD(a + b);
		break;
	case IR_SUB:
		if (LISP_EQ(IR_GET(state, x.b).v, TAG_SMI(0))) return x.a;
		if (!IS_VAR(x.b)) KFOLD(a - b);
		if (LISP_EQ(IR_GET(state, x.a).v, TAG_SMI(0)))
			x = (union Node){ .op = IR_NEG, .a = x.b };
		break;

	case IR_CAR: case IR_CDR: break; // TODO setc[ad]r
	}
	// Common Subexpression Elimination (CSE)
	union Node o;
	for (Ref ref = state->chain[x.op], lim = MAX(x.a, x.b); ref > lim; ref = o.prev) {
		o = IR_GET(state, ref);
		if (o.a == x.a && o.b == x.b) return o.ty << REF_TYPE_SHIFT | ref;
	}
out_no_cse: return emit(state, x);
}

/** Coerces @a ref to @a ty.
 *
 * @return Whether the type of @a ref was compatible with @a ty.
 */
static bool guard_type(struct JitState *state, IrRef *ref, uint8_t ty) {
	uint8_t ty1 = ty & IR_TYPE, ty2 = *ref >> REF_TYPE_SHIFT & IR_TYPE;
	if (ty1 == TY_ANY || ty2 == ty1) return true;
	// If ty </: ref->ty, then type error is imminent
	if (IS_VAR(*ref))
		// TODO This can remove IR_EFFECTFUL from *ref
		*ref = (IR_GET(state, *ref).ty = IR_GUARD | ty) << REF_TYPE_SHIFT | (Ref)*ref;
	return ty2 == TY_ANY;
}

static void guard_value(struct JitState *state, IrRef *ref, LispObject value) {
	if (!IS_VAR(*ref)) return;
	take_snapshot(state);
	enum LispType ty = IR_GET(state, *ref).ty = lisp_type(value);
	IrRef k = emit_const(state, ty, value);
	emit_opt(state, (union Node) {{ IR_EQ, IR_EFFECTFUL | ty, *ref, k, {} }});
	*ref = k;
}

[[gnu::noinline]] static IrRef sload(struct JitState *state, int slot) {
	take_snapshot(state); // Type guard may be added
	return state->bp[slot] = emit(state, (union Node)
		{ .op = IR_SLOAD, .ty = TY_ANY, .a = state->base_offset + slot });
}
/** Emits a load of stack slot @a i unless it is already loaded. */
#define SLOT(state, i) ((state)->bp[i] ? (state)->bp[i] : sload(state, i))

/** Emits an instruction to load the given upvalue. */
static IrRef uref(struct JitState *state, uintptr_t *bp, uint8_t idx) {
	struct Closure *closure = UNTAG_OBJ(*bp);
	struct Upvalue *upvalue = closure->upvalues[idx];
	IrRef fn = SLOT(state, 0);
	if (!upvalue->is_mut) { // Inlineable?
		if (!closure->prototype->is_toplevel)
			guard_value(state, state->bp, /* this closure */ *bp);
		LispObject v = *upvalue->location;
		return emit_const(state, lisp_type(v), v);
	}
	take_snapshot(state);
	return emit_opt(state, (union Node) {{ IR_ULOAD, TY_ANY, .a = fn, .b = idx }});
}

#define SUBST_GET(subst, ref) (*(Ref *) ((subst) + (ref) * sizeof(Ref)))
static void subst_snapshot(struct JitState *state, uintptr_t subst,
	struct Snapshot *os, struct Snapshot *loopsnap) {
	struct Snapshot *ns = state->snapshots + state->num_snapshots;
	unsigned offset = ns[-1].beg < state->end
		? ++state->num_snapshots, state->num_stack_entries
		: (--ns)->offset, // Overwrite previous snapshot
		lim = os->num_entries + loopsnap->num_entries;
	if (MAX_SNAPSHOT_ENTRIES - offset < lim) { nyi(state); return; }
	struct SnapshotEntry
		*o = state->stack_entries + os->offset, *oend = o + os->num_entries,
		*l = state->stack_entries + loopsnap->offset, *lend = l + loopsnap->num_entries,
		*n = state->stack_entries + offset, *nbeg = n;
	while (o < oend) {
		if (l < lend) {
			if (l->slot < o->slot) { *n++ = *l++; continue; }
			if (l->slot == o->slot) ++l; // Shadowed
		}
		struct SnapshotEntry x = *o++;
		if (IS_VAR(x.ref)) x.ref = SUBST_GET(subst, x.ref);
		*n++ = x;
	}
	while (l < lend) *n++ = *l++;
	*ns = (struct Snapshot)
		{ .beg = state->end, .pc = os->pc, .offset = offset,
		  .num_entries = n - nbeg, .base_offset = os->base_offset };
	state->num_stack_entries = offset + ns->num_entries;
}

/** Peels off a preamble from the loop.
 *
 * Performs Loop-Invariant Code Motion (LICM) by designating current
 * nodes as a preamble and reinterpreting each node with CSE via @ref
 * emit_opt().
 *
 * @see ARDÖ, Håkan; BOLZ, Carl Friedrich; FIJABKOWSKI, Maciej.
 *      Loop-aware optimizations in PyPy's tracing JIT. In:
 *      Proceedings of the 8th symposium on Dynamic languages. 2012.
 *      p. 63-72.
 */
static void peel_loop(struct JitState *state) {
	unsigned preamble_end = state->end, num_phis = 0;
	struct Snapshot *s = state->snapshots, *loopsnap = s + state->num_snapshots - 1;
	// Separate preamble from loop body by LOOP instruction
	emit(state, (union Node) { .op = IR_LOOP, .ty = IR_EFFECTFUL | TY_ANY });
	++loopsnap->beg;

	Ref subst_buf[MAX_TRACE_LEN], phis[12];
	// Map of virtuals in the preamble onto virtuals of the peeled loop
	uintptr_t subst = (uintptr_t) subst_buf - IR_BIAS * sizeof *subst_buf;
	for (Ref i = REF_FIRST; i < preamble_end; ++i) {
		if (i >= s->beg) subst_snapshot(state, subst, s++, loopsnap);

		union Node insn = IR_GET(state, i);
		if (IS_VAR(insn.a)) insn.a = SUBST_GET(subst, insn.a);
		if (IS_VAR(insn.b)) insn.b = SUBST_GET(subst, insn.b);

		IrRef ref = emit_opt(state, insn), j = (Ref) ref;
		if (j != i && j < preamble_end) { // Loop-carried dependency
			// SLOADs of arguments varied in tail call give rise to φ:s
			if (IS_VAR(ref))
				if (num_phis < LENGTH(phis)) phis[num_phis++] = ref; else nyi(state);
			else if (!ref) continue;
			// In case of type-instability, need to emit conversion
			// since later instructions expect the previous type.
			if (!guard_type(state, &ref, insn.ty)) nyi(state);
		}
		SUBST_GET(subst, i) = ref;
	}

	for (unsigned i = 0; i < num_phis; ++i) { // Emit φ-functions
		Ref lref = phis[i], rref = SUBST_GET(subst, lref);
		assert(IS_VAR(rref) && "constant variant ref");
		// TODO φ:s whose arguments are the same or other redundant
		// φ:s are in turn redundant and eliminable.
		if (lref == rref) continue; // Redundant φ
		emit(state, (union Node) {{ IR_PHI, IR_EFFECTFUL | TY_ANY, lref, rref, {} }});
	}
}

/** Call frame information .eh_frame section. */
static const struct [[gnu::packed]] EhFrame {
	alignas(void *) struct [[gnu::packed]] {
		uint32_t length, cie_id;
		uint8_t version;
		char augmentation[5];
		uint8_t code_alignment_factor, data_alignment_factor,
			return_address_register, augmentation_size;
		struct [[gnu::packed]] {
			uint8_t personality_enc;
			_Unwind_Personality_Fn personality_routine;
			uint8_t code_enc, lsda_enc;
		} aug;
	} cie; ///< Common Information Entry (CIE).
	alignas(void *) struct [[gnu::packed]] {
		uint32_t length, cie_pointer;
		uint32_t initial_location, address_range;
		uint8_t augmentation_size;
		void *lsda;
		// No call frame instructions; handled by jit_personality()
	} fde; ///< Frame Description Entry (FDE).
	alignas(void *) uint32_t length;
} eh_frame = {
	{ sizeof eh_frame.cie - sizeof eh_frame.length, 0, 1, "zPRL", 1, 1, RA,
	  sizeof eh_frame.cie.aug,
	  { DW_EH_PE_absptr, NULL, DW_EH_PE_pcrel | DW_EH_PE_udata4, DW_EH_PE_absptr } },
	{ sizeof eh_frame.fde - sizeof eh_frame.length,
	  offsetof(struct EhFrame, fde.cie_pointer),
	  sizeof eh_frame - offsetof(struct EhFrame, fde.initial_location),
	  MCODE_CAPACITY - sizeof eh_frame, sizeof eh_frame.fde.lsda, NULL },
	0
};

struct RegAlloc {
	struct Assembler as;
	struct JitState *state;
	RegSet available, clobbers, phi_regs; ///< Bitset of registers used for φ:s.
	uint8_t num_spill_slots, snapshot_idx;
	Ref next_snapshot_beg;
#ifndef NDEBUG
	uint8_t *prev_p;
#endif
	uint8_t *end;
	/** The LuaJIT register cost model (discounting φ).
	 *
	 * The IR reference is used directly as spilling heuristic:
	 *
     *     --constants--|--invariants-+-variants--> higher cost
     *               IR_BIAS       IR_LOOP
     *
     * corresponding to the live interval length heuristic, with
     * rematerializing constants costing the least.
	 */
	alignas(32) Ref reg_costs[NUM_REGS];
	Ref phi_refs[NUM_REGS]; ///< For each #phi_regs bit, its corresponding "in".
};

static bool is_asm_full(struct RegAlloc *ctx) {
#ifndef NDEBUG
	assert(ctx->prev_p - ctx->as.p <= ASM_HIWATER && "missing overflow check");
	ctx->prev_p = ctx->as.p;
#endif
	return UNLIKELY(ctx->as.p < ctx->as.buf);
}

static bool is_nop(union Node x) { return x.reg == 0xff && !(x.ty & IR_EFFECTFUL); }

/** Spills @a ref, emitting a reload. */
static enum Register reload(struct RegAlloc *ctx, Ref ref) {
	union Node *x = &IR_GET(ctx->state, ref);
	assert(HAS_REG(*x) && "evicting unallocated virtual");
	enum Register reg = x->reg;
	if (ref >= REF_FIRST) {
		if (!x->spill_slot && !(x->spill_slot = ++ctx->num_spill_slots))
			nyi(ctx->state); // Out of spill slots
		// Reload from stack
		asm_rmrd(&ctx->as, 1, XI_MOVrm, reg, rsp, (x->spill_slot - 1) * sizeof x->v);
	} else { // (Re-)materialize constant
		assert(ref == REF_BP);
		asm_rmrd(&ctx->as, 1, XI_MOVrm, reg,
			REG_LISP_CTX, offsetof(struct LispCtx, bp));
	}
	x->reg |= REG_NONE;
	ctx->available |= 1 << reg;
	ctx->clobbers |= 1 << reg;
	return reg;
}

/** Spills one of the registers in @a mask. */
[[gnu::cold]] static enum Register evict(struct RegAlloc *ctx, RegSet mask) {
	assert(!(ctx->available & mask) && "redundant eviction");
	mask &= ~ctx->available & REG_ALL;
	Ref min_cost = UINT16_MAX;
	for (unsigned i = 0; i < NUM_REGS; ++i)
		if (LIKELY(1 << i & mask)) min_cost = MIN(ctx->reg_costs[i], min_cost);
	assert(min_cost < UINT16_MAX && "no available registers");
	return reload(ctx, min_cost);
}

static enum Register reg_alloc(struct RegAlloc *ctx, RegSet mask) {
	return ctx->available & mask
		? stdc_trailing_zeros(ctx->available & mask) : evict(ctx, mask);
}

/** Allocates a register for the definition of @a ref. */
static enum Register reg_def(struct RegAlloc *ctx, Ref ref, RegSet mask) {
	assert(IS_VAR(ref));
	union Node x = IR_GET(ctx->state, ref);
	enum Register reg
		= HAS_REG(x) && 1 << x.reg & mask ? x.reg // Already allocated
		: reg_alloc(ctx, mask);
	if (HAS_REG(x)) {
		if (reg != x.reg) // Existing allocation was masked
			asm_mov(&ctx->as, x.reg, reg);
		ctx->available |= 1 << x.reg; // Free register
		ctx->clobbers |= 1 << x.reg;
	}
	ctx->clobbers |= 1 << reg;
	// Save ASAP as exits use spilled value of split virtual over its register
	if (x.spill_slot)
		asm_rmrd(&ctx->as, 1, XI_MOVmr, reg, rsp, (x.spill_slot - 1) * sizeof x.v);
	return reg;
}

/** Allocates a register for usage of @a ref.
 *
 * @note If @a ref already has a register, it must be in @a mask.
 */
static enum Register reg_use(struct RegAlloc *ctx, Ref ref, RegSet mask) {
	union Node *x = &IR_GET(ctx->state, ref);
	assert(IS_VAR(ref));
	if (HAS_REG(*x)) { assert(1 << x->reg & mask); return x->reg; }
	RegSet available = ctx->available & mask;
	enum Register hint = x->reg % stdc_bit_ceil_uc(NUM_REGS),
		reg = 1 << hint & available ? hint : reg_alloc(ctx, mask);
	ctx->available &= ~(1 << reg);
	ctx->reg_costs[reg] = ref;
	return x->reg = reg;
}

static void asm_exit_trampolines(struct Assembler *restrict as) {
	void side_exit_handler();
	asm_write32(as, REL32(as->p, side_exit_handler));
	*--as->p = XI_JMP;
	for (unsigned i = 0; i < MAX_SNAPSHOTS; ++i) {
		if (i) {
			*--as->p = (4 * i - 2) & 0x7f; // Chain jumps if i>=32
			*--as->p = XI_JMPs;
		}
		*--as->p = i;
		*--as->p = XI_PUSHib;
	}
}

#define EXIT_TRAMPOLINE(end, exit_num) ((end) - 7 - 4 * (exit_num))
/** Emits a conditional jump to the side exit trampoline. */
static void asm_guard(struct RegAlloc *ctx, enum Cc cc) {
	uint8_t *end = ctx->as.buf - sizeof eh_frame - ASM_HIWATER + MCODE_CAPACITY,
		*target = EXIT_TRAMPOLINE(end, ctx->snapshot_idx);
	asm_write32(&ctx->as, REL32(ctx->as.p, target));
	*--ctx->as.p = XI_Jcc | cc;
	*--ctx->as.p = 0x0f;
}

static void asm_type_guard(struct RegAlloc *ctx, Ref ref) {
	uint8_t ty = IR_GET(ctx->state, ref).ty & IR_TYPE;
	enum Register reg = reg_use(ctx, ref, -1);
	if (ty == LISP_NIL) {
		asm_guard(ctx, CC_NE);
		asm_grp1_imm(&ctx->as, 0, XG_CMP, reg, TAG_OBJ(offsetof(struct LispCtx, nil)));
		return;
	} else if (ty != LISP_INTEGER) {
		asm_guard(ctx, CC_NE);
		*--ctx->as.p = ty;
		asm_rmrd(&ctx->as, 0, 0x80, (uint8_t) XG_CMP,
			reg, offsetof(struct LispObjectHeader, tag) - 1);
	}
	asm_guard(ctx, CC_E ^ (ty == LISP_INTEGER));
	*--ctx->as.p = 0x1;
	asm_rr(&ctx->as, 0, XI_TESTmi8, 0, reg);
}

static void asm_store(struct RegAlloc *ctx, enum Register base, int32_t slot, uint8_t ty, Ref ref) {
	union Node x = IR_GET(ctx->state, ref);
	if (IS_VAR(ref)) {
		enum Register reg = reg_use(ctx, ref, ~(1 << base));
		asm_rmrd(&ctx->as, 1, XI_MOVmr, reg, base, slot * sizeof x.v);
	} else if (ty == LISP_INTEGER) {
		asm_write32(&ctx->as, x.v);
		asm_rmrd(&ctx->as, 0, XI_MOVmi, 0, base, slot * sizeof x.v);
	} else asm_mov_mi64(&ctx->as, base, slot * sizeof x.v, x.v);
}

/** Assembles synchronization of interpreter stack with on-trace state. */
static void asm_stack_restore(struct RegAlloc *ctx) {
	enum Register bp = reg_use(ctx, REF_BP, -1);
	int32_t dbp = ctx->state->base_offset * sizeof(LispObject);
	if (dbp) // Shift base pointer to next frame
		asm_rmrd(&ctx->as, 1, asm_imm_grp1_op(&ctx->as, dbp),
			(uint8_t) XG_ADD, REG_LISP_CTX, offsetof(struct LispCtx, bp));

	struct Snapshot *snapshot = ctx->state->snapshots + ctx->state->num_snapshots - 1;
	FOR_SNAPSHOT_ENTRIES(snapshot, ctx->state->stack_entries, e)
		if (!is_asm_full(ctx)) asm_store(ctx, bp, e->slot, e->ty, e->ref);
}

static void asm_uload(struct RegAlloc *ctx, Ref ref, union Node x) {
	enum Register reg = reg_def(ctx, ref, -1), fn = reg_use(ctx, x.a, -1);
	asm_rmrd(&ctx->as, 1, XI_MOVrm, reg, reg, 0);
	asm_rmrd(&ctx->as, 1, XI_MOVrm, reg, reg, offsetof(struct Upvalue, location));
	asm_rmrd(&ctx->as, 1, XI_MOVrm, reg, fn, offsetof(struct Closure, upvalues[x.b]) - 1);
}

static void asm_cmp(struct RegAlloc *ctx, union Node x) {
	assert(IS_VAR(x.a));
	enum Cc cc = x.op < IR_EQ ? CC_L + x.op - IR_LT : CC_E + x.op - IR_EQ;
	asm_guard(ctx, cc_negate(cc));
	enum Register reg1 = reg_use(ctx, x.a, -1);
	if (IS_VAR(x.b)) {
		enum Register reg2 = reg_use(ctx, x.b, ~(1 << reg1));
		asm_rr(&ctx->as, 0, IMM_GRP1_MR(XG_CMP), reg2, reg1);
	} else asm_grp1_imm(&ctx->as, 0, XG_CMP, reg1, IR_GET(ctx->state, x.b).v);
}

static void asm_loop(struct RegAlloc *ctx) {
	// Reload invariants whose registers get clobbered
	FOR_ONES(reg, ctx->clobbers & ~(ctx->available | ctx->phi_regs))
		if (!is_asm_full(ctx)) reload(ctx, ctx->reg_costs[reg]);

	// φ-resolution
	// TODO Shuffle φ-registers without always spilling in between
	FOR_ONES(reg, ctx->phi_regs) {
		Ref lref = ctx->phi_refs[reg];
		union Node *in = &IR_GET(ctx->state, lref);
		if (LIKELY(in->reg == reg) || is_asm_full(ctx)) continue;
		if (HAS_REG(*in)) reload(ctx, lref);
		if (!(1 << reg & ctx->available)) reload(ctx, ctx->reg_costs[reg]);
	}
	FOR_ONES(reg, ctx->phi_regs) {
		Ref lref = ctx->phi_refs[reg];
		union Node *in = &IR_GET(ctx->state, lref);
		if (LIKELY(!in->spill_slot) || is_asm_full(ctx)) continue;
		reg_def(ctx, lref, 1 << reg); // Resave "in" on each iteration
		in->ty |= IR_MARK; // Remember that spilling is handled by loop
		reg_use(ctx, lref, 1 << reg); // Allocate (now free) register
	}

	int32_t jmp_dest = REL32(ctx->end, ctx->as.p);
	memcpy(ctx->end - sizeof jmp_dest, &jmp_dest, sizeof jmp_dest);
}

static void asm_phi(struct RegAlloc *ctx, union Node x) {
	union Node in = IR_GET(ctx->state, x.a), out = IR_GET(ctx->state, x.b);
	enum Register dst = in.reg & ~REG_NONE,
		src = HAS_REG(out) ? out.reg : reg_use(ctx, x.b, HAS_REG(in) ? -1 : 1 << dst);
	if (src != dst) asm_mov(&ctx->as, dst, src);
	ctx->phi_refs[dst] = x.a;
}

static void asm_ret_guard(struct RegAlloc *ctx, Ref pc_ref) {
	enum Register bp = reg_use(ctx, REF_BP, -1);
	asm_guard(ctx, CC_NE); // Guard return address
	asm_write32(&ctx->as, IR_GET(ctx->state, pc_ref).v);
	asm_rmrd(&ctx->as, 0, 0x81, (uint8_t)XG_CMP, bp, sizeof(LispObject));
}

static void asm_call(struct RegAlloc *ctx, Ref ref, union Node x) {
	reg_def(ctx, ref, 1 << rax);
	// Evict caller-saved registers
	FOR_ONES(reg, REG_ALL & ~CALLEE_SAVED_REGS & ~ctx->available)
		reload(ctx, ctx->reg_costs[reg]);
	ctx->clobbers |= REG_ALL & ~CALLEE_SAVED_REGS;

	struct LispSubr *f = UNTAG_OBJ(IR_GET(ctx->state, x.a).v);
	asm_write32(&ctx->as, REL32(ctx->as.p, f->f));
	*--ctx->as.p = XI_CALL;

#define ARG_REGS (1 << rdi | 1 << rsi | 1 << rdx | 1 << rcx | 1 << r8 | 1 << r9)
	uint32_t arg_regs = rdi | rsi << 4 | rdx << 8 | rcx << 12 | r8 << 16 | r9 << 20;
	asm_mov(&ctx->as, arg_regs & 0xf, REG_LISP_CTX);
	asm_loadu64(&ctx->as, (arg_regs >>= 4) & 0xf, x.b);
	enum Register args_reg = (arg_regs >>= 4) & 0xf;
	for (unsigned i = x.b; i--;) {
		if (is_asm_full(ctx)) return;
		union Node arg = IR_GET(ctx->state, ref + 1 + i);
		asm_store(ctx, args_reg, i, arg.ty, arg.a);
	}
	asm_rmrd(&ctx->as, 1, XI_LEA, args_reg, rsp, ctx->num_spill_slots * sizeof x.v);
	if (ckd_addassign(&ctx->num_spill_slots, x.b)) nyi(ctx->state);

	// Hoist RET-guard to not redo TAILCALL
	if ((x = IR_GET(ctx->state, ref + x.b + 1)).op == IR_RET) asm_ret_guard(ctx, x.a);
}

static void asm_ret(struct RegAlloc *ctx, union Node x) {
	enum Register bp = reg_use(ctx, REF_BP, -1);
	asm_rmrd(&ctx->as, 1, XI_MOVmr, bp, REG_LISP_CTX, offsetof(struct LispCtx, bp));
	asm_grp1_imm(&ctx->as, 1, XG_SUB, bp, x.b * sizeof x.v);
	asm_ret_guard(ctx, x.a);
}

/** Fixes up 2-operand instruction by moving left operand to destination. */
static void asm_left(struct RegAlloc *ctx, enum Register dst, Ref ref) {
	union Node a = IR_GET(ctx->state, ref);
	if (!IS_VAR(ref)) asm_loadu64(&ctx->as, dst, (uint32_t)a.v);
	else if (HAS_REG(a)) asm_mov(&ctx->as, dst, a.reg);
	else reg_use(ctx, ref, 1 << dst);
}

static void asm_neg(struct RegAlloc *ctx, Ref ref) {
	enum Register dst = reg_def(ctx, ref, -1);
	asm_rr(&ctx->as, 0, XI_GRP3, (uint8_t)XG_NEG, dst);
	asm_left(ctx, dst, IR_GET(ctx->state, ref).a);
}

static void asm_arith(struct RegAlloc *ctx, enum ImmGrp1 op, Ref ref) {
	union Node x = IR_GET(ctx->state, ref), b = IR_GET(ctx->state, x.b);

	asm_guard(ctx, CC_O);

	RegSet mask = ~(IS_VAR(x.b) && HAS_REG(b) ? 1 << b.reg : 0);
	enum Register dst = reg_def(ctx, ref, mask);
	if (IS_VAR(x.b)) {
		enum Register src = reg_use(ctx, x.b, ~(1 << dst));
		asm_rr(&ctx->as, 0, IMM_GRP1_MR(op), src, dst);
	} else asm_grp1_imm(&ctx->as, 0, op, dst, b.v);
	asm_left(ctx, dst, x.a);
}

static void asm_proj(struct RegAlloc *ctx, Ref ref, size_t offset) {
	union Node x = IR_GET(ctx->state, ref);
	enum Register dst = reg_def(ctx, ref, -1), src = reg_use(ctx, x.a, -1);
	asm_rr(&ctx->as, 1, IMM_GRP1_MR(XG_ADD), REG_LISP_CTX, dst); // Uncompress
	asm_rmrd(&ctx->as, 0, XI_MOVrm, dst, src, offset - 1);
}

static void patch_exit(struct LispTrace *parent, uint8_t exit_num, struct LispTrace *trace) {
#pragma GCC diagnostic push
#pragma GCC diagnostic ignored "-Wpedantic"
	uint8_t *beg = (uint8_t *) parent->f, *end = beg + parent->mcode_size,
		*page = (uint8_t *) ((uintptr_t) beg & ~(page_size() - 1)),
		*trampoline = EXIT_TRAMPOLINE(beg + parent->mcode_tail, exit_num);
#pragma GCC diagnostic pop

	parent->next = trace;
	if (mprotect(page, end - page, PROT_READ | PROT_WRITE))
		err: die("mprotect failed");
	for (uint8_t *p = beg; p < end; p += asm_insn_len(p)) {
		int32_t dest;
		memcpy(&dest, p + 2, sizeof dest);
		if (!(*p == 0x0f && (p[1] & 0xf0) == XI_Jcc
				&& dest == REL32(p + 6, trampoline))) continue;
		dest = REL32(p + 6, trace->f);
		memcpy(p + 2, &dest, sizeof dest);
	}
	if (mprotect(page, end - page, PROT_EXEC)) goto err;
	__builtin___clear_cache(beg, end);
}

void __register_frame(const void *);
void __deregister_frame(const void *);

struct dwarf_eh_bases { uintptr_t tbase, dbase, func; };
void *_Unwind_Find_FDE(const void *pc, struct dwarf_eh_bases *bases);

static _Unwind_Reason_Code jit_personality(int version, _Unwind_Action actions,
	_Unwind_Exception_Class, struct _Unwind_Exception *exception_object,
	struct _Unwind_Context *context) {
	if (UNLIKELY(version != 1)) return _URC_FATAL_PHASE1_ERROR;

	if (actions & _UA_SEARCH_PHASE) return _URC_HANDLER_FOUND;
	else if (actions & _UA_CLEANUP_PHASE) {
		struct LispCtx *ctx = (struct LispCtx *)_Unwind_GetGR(context, REG_LISP_CTX);

		/* struct LispCtx *ctx2 = _Unwind_GetLanguageSpecificData(context); */
		/* assert(ctx2 == ctx); */

		_Unwind_SetGR(context, /* %rax */ 0, ctx->current_trace->num_spill_slots);
		_Unwind_SetGR(context, /* %rdx */ 1, (_Unwind_Word)exception_object);
		void jit_unwind_stub();
		_Unwind_SetIP(context, (_Unwind_Word)jit_unwind_stub);
		return _URC_INSTALL_CONTEXT;
	} else unreachable();
}

static struct LispTrace *assemble_trace(struct LispCtx *lisp_ctx, enum TraceLink link_type) {
	struct JitState *state = lisp_ctx->jit_state;
	state->need_snapshot = true, take_snapshot(state);
	if (link_type == TRACE_LINK_LOOP) peel_loop(state);
	if (UNLIKELY(state->is_aborted)) return NULL;
	state->snapshots[0].beg = REF_FIRST;

#define ALIGN_PAGE(p) ((void *) ((uintptr_t) (p) & ~(page_size() - 1)))
	if (LIKELY(state->as.p > state->as.buf)) {
		if (mprotect(ALIGN_PAGE(state->as.p), 1, PROT_WRITE)) die("mprotect failed");
	} else {
		if (false) err_realloc:
			if (mprotect(ALIGN_PAGE(state->as.p), 1, PROT_EXEC)) die("mprotect failed");
		if (!LIKELY(asm_init(&state->as))) return NULL;
#if !USE_SJLJ
		struct EhFrame *p = (struct EhFrame *)state->as.buf;
		memcpy(p, &eh_frame, sizeof eh_frame);
		p->cie.aug.personality_routine = jit_personality;
		p->fde.lsda = lisp_ctx;
		__register_frame(&p->fde);
		struct dwarf_eh_bases bases [[maybe_unused]];
		assert(_Unwind_Find_FDE(p + 1, &bases) && "bad unwind table registration");
#endif
		state->as.buf += sizeof eh_frame + ASM_HIWATER;
		asm_exit_trampolines(&state->as);
	}
	bool is_pload_ok = false;
do_retry:
	struct RegAlloc ctx =
		{ .as = state->as, .state = state, .available = REG_ALL, .end = state->as.p,
#ifndef NDEBUG
		  .prev_p = state->as.p,
#endif
		  .snapshot_idx = state->num_snapshots, .next_snapshot_beg = UINT16_MAX };
	// Initialize registers as unallocated and add hints
	for (Ref ref = IR_BIAS; ref < state->end; ++ref) {
		union Node *x = &IR_GET(state, ref);
		x->spill_slot = 0;
		switch (x->op) {
		case IR_PLOAD: x->reg = x->a | REG_NONE; x->spill_slot = x->b; break;
		case IR_CALL: x->reg = rax | REG_NONE; break;
		case IR_PHI:
			union Node *in = &IR_GET(state, x->a);
			// Pick φ registers from opposite end to reduce collisions
			enum Register dst = stdc_bit_width(REG_ALL & ~ctx.phi_regs) - 1;
			ctx.phi_regs |= 1 << dst;
			in->reg = dst | REG_NONE;
			[[fallthrough]];
		default: x->reg = -1; break;
		}
	}
	*(ctx.as.p -= 1 + sizeof(int32_t)) = XI_JMP; // Loop backedge placeholder
	switch (link_type) {
	case TRACE_LINK_LOOP: break;
	case TRACE_LINK_INTERPR:
		void side_exit_interpr();
		int32_t jmp_dest = REL32(ctx.end, side_exit_interpr);
		memcpy(ctx.end - sizeof jmp_dest, &jmp_dest, sizeof jmp_dest);
		asm_grp1_imm(&ctx.as, 1, XG_ADD,
			rsp, state->parent->num_spill_slots * sizeof(void *));
		struct Snapshot *snapshot = state->snapshots + state->num_snapshots - 1;
		asm_loadu64(&ctx.as, rdx, state->base_offset);
		asm_loadu64(&ctx.as, rax, snapshot->pc.p);
		state->base_offset = 0;
		if (false) case TRACE_LINK_ROOT: case TRACE_LINK_UPREC:
			ctx.as.p -= /* ADD rsp, imm32 */ 7;
		asm_stack_restore(&ctx);
		break;
	default: unreachable();
	}

	for (Ref ref = state->end; ref-- > REF_FIRST;) {
		if (ref < ctx.next_snapshot_beg) {
			struct Snapshot *snapshot = state->snapshots + --ctx.snapshot_idx;
			ctx.next_snapshot_beg = snapshot->beg;
			// Start live ranges of virtuals escaping into snapshot
			FOR_SNAPSHOT_ENTRIES(snapshot, state->stack_entries, e)
				if (IS_VAR(e->ref) && !IR_GET(state, e->ref).spill_slot
					&& !is_asm_full(&ctx)) reg_use(&ctx, e->ref, -1);
		}

		union Node x = IR_GET(state, ref);
		if (is_nop(x)) continue; // Dead-code elimination (DCE)
		if (is_asm_full(&ctx)) goto err_realloc;
		if (x.ty & IR_GUARD) asm_type_guard(&ctx, ref);
		switch (x.op) {
		case IR_SLOAD:
			enum Register reg = reg_def(&ctx, ref, -1), bp = reg_use(&ctx, REF_BP, -1);
			asm_rmrd(&ctx.as, 1, XI_MOVrm, reg, bp, x.a * sizeof x.v);
			break;
		case IR_GLOAD:
			struct LispSymbol *sym = UNTAG_OBJ(IR_GET(state, x.a).v);
			int32_t p = GC_COMPRESS(&sym->value).p;
			reg = reg_def(&ctx, ref, -1);
			asm_rmrd(&ctx.as, 1, XI_MOVrm, reg, REG_LISP_CTX, p);
			break;
		case IR_ULOAD: asm_uload(&ctx, ref, x); break;
		case IR_PLOAD:
			if (/* inherited spilled? */ x.b) { if (HAS_REG(x)) reload(&ctx, ref); }
			else reg_def(&ctx, ref, 1 << x.a);
			// Known side trace stack usage: Rectify parent spill slots and redo
			if (ref == REF_FIRST && !is_pload_ok && ctx.num_spill_slots) {
				if (ckd_addassign(&ctx.num_spill_slots, ctx.num_spill_slots % 2)) goto err;
				union Node *y = &IR_GET(state, ref);
				do if (y->b) y->b += ctx.num_spill_slots; while ((++y)->op == IR_PLOAD);
				is_pload_ok = true;
				goto do_retry;
			}
			break;
		case IR_EQ: case IR_NEQ:
		case IR_LT: case IR_GE: case IR_LE: case IR_GT: asm_cmp(&ctx, x); break;
		case IR_CALL: asm_call(&ctx, ref, x); break;
		case IR_CALLARG: break;
		case IR_RET: asm_ret(&ctx, x); break;
		case IR_LOOP: asm_loop(&ctx); break;
		case IR_PHI: asm_phi(&ctx, x); break;
		default: unreachable();

		case IR_NEG: asm_neg(&ctx, ref); break;
		case IR_ADD: asm_arith(&ctx, XG_ADD, ref); break;
		case IR_SUB: asm_arith(&ctx, XG_SUB, ref); break;
		case IR_CAR: asm_proj(&ctx, ref, offsetof(struct LispPair, car)); break;
		case IR_CDR: asm_proj(&ctx, ref, offsetof(struct LispPair, cdr)); break;
		}
	}

	if (is_asm_full(&ctx)) goto err_realloc;
	FOR_ONES(reg, ctx.phi_regs) {
		union Node in = IR_GET(state, ctx.phi_refs[reg]);
		if (in.spill_slot && !(in.ty & IR_MARK)) nyi(state); // Spilled outside loop
	}
	if (HAS_REG(IR_GET(state, REF_BP))) reload(&ctx, REF_BP);
	assert(ctx.available == REG_ALL);
	if (ckd_addassign(&ctx.num_spill_slots, ctx.num_spill_slots % 2)) // 16-byte align stack
		nyi(state);
	unsigned dsp = ctx.num_spill_slots * sizeof(LispObject);
	if (dsp) asm_grp1_imm(&ctx.as, 1, XG_SUB, rsp, dsp);

	struct LispTrace *result;
	unsigned len = state->num_consts + state->end - IR_BIAS;
	if (UNLIKELY(state->is_aborted)
		|| !(result = malloc(sizeof *result + len * sizeof *state->trace
				+ state->num_snapshots * sizeof *state->snapshots
				+ state->num_stack_entries * sizeof *state->stack_entries))) goto err;

	uintptr_t target = (uintptr_t) ctx.as.p;
	switch (link_type) {
	case TRACE_LINK_INTERPR: break;
	case TRACE_LINK_ROOT:
		target = (uintptr_t) state->link->f;
		if (ckd_addassign(&ctx.num_spill_slots, state->parent->num_spill_slots))
			goto err_free_trace;
		dsp = ctx.num_spill_slots * sizeof(LispObject);
		++state->parent->root->num_children;
		[[fallthrough]];
	case TRACE_LINK_UPREC: // Patch tail
		struct Assembler as = { ctx.end -= dsp > INT8_MAX ? 0 : dsp ? 3 : 7, NULL };
		asm_write32(&as, REL32(as.p, target));
		*--as.p = XI_JMP;
		if (dsp) asm_grp1_imm(&as, 1, XG_ADD, rsp, dsp);
		[[fallthrough]];
	case TRACE_LINK_LOOP:
		asm_mov_mi64(&ctx.as, REG_LISP_CTX,
			offsetof(struct LispCtx, current_trace), (uintptr_t) result);
		break;
	default: unreachable();
	}

	*result = (struct LispTrace) {
		.f = asm_assemble(&ctx.as, ctx.end),
		.len = len, .num_consts = state->num_consts,
		.num_snapshots = state->num_snapshots,
		.num_spill_slots = ctx.num_spill_slots,
		.mcode_size = ctx.end - ctx.as.p,
		.mcode_tail = ctx.as.buf - sizeof eh_frame - ASM_HIWATER + MCODE_CAPACITY - ctx.as.p,
		.start_pc = state->start_pc,
		.next = state->parent ? state->parent->next : NULL,
		.root = state->parent ? state->parent->root : result,
	};
	char *p = result->data;
	size_t size = len * sizeof *state->trace;
	memcpy(p, state->trace + MAX_CONSTS - state->num_consts, size);
	p += size;
	memcpy(p, state->snapshots, size = state->num_snapshots * sizeof *state->snapshots);
	p += size;
	memcpy(p, state->stack_entries, state->num_stack_entries * sizeof *state->stack_entries);

	state->as = ctx.as;
	if (state->parent) patch_exit(state->parent, state->side_exit_num, result);
	return result;
err_free_trace: free(result);
err: if (mprotect(ALIGN_PAGE(state->as.p), 1, PROT_EXEC)) die("mprotect failed");
	return NULL;
}

static void penalize(struct JitState *state) {
	if (state->parent) return; // Handled in restore_snapshot()

	struct Penalty *slot = state->penalties, *end = slot + LENGTH(state->penalties);
	do if (slot->pc == state->start_pc) goto found; while (++slot < end);

	slot = &state->penalties[state->next_penalty_slot++ % LENGTH(state->penalties)];
	*slot = (struct Penalty) { .pc = state->start_pc, .value = TRACE_ATTEMPTS };
found:
	if (!--slot->value)
		state->start_pc[-1].op = FHDR_INTERPR; // Blacklist
}

static IrRef record_subr(struct LispCtx *ctx, struct JitState *state, uintptr_t *bp, struct Instruction x) {
	IrRef ref = SLOT(state, x.a), a = 0, b = 0;
	struct LispSubr *subr = UNTAG_OBJ(bp[x.a]);

	union Node fn_node = IR_GET(state, ref);
	if (IS_VAR(ref) && !(fn_node.op == IR_GLOAD && subr->jit_id &&
			lisp_symbol_to_keyword(ctx, IR_GET(state, fn_node.a).v) >= LISP_KW_F_EQ))
		guard_value(state, &ref, bp[x.a]);

	switch (x.c) {
	case 2: b = state->bp[x.a + 2 + 1]; [[fallthrough]];
	case 1: a = SLOT(state, x.a + 2);
	case 0: default: break;
	}

	switch (subr->jit_id) {
	case JIT_F_EQ:
		enum SsaOp cmp_op = IR_EQ; // TODO Only for types with referential equality
	do_record_cmp:
		LispObject value = subr->f(ctx, x.c, bp + x.a + 2);
		enum SsaOp op = cmp_op ^ NILP(ctx, value);
		emit_opt(state, (union Node) {{ op, IR_EFFECTFUL | TY_ANY, a, b, {} }});
		return emit_const(state, lisp_type(value), value);
	case JIT_F_LT:
		cmp_op = IR_LT;
		guard_type(state, &a, LISP_INTEGER);
		guard_type(state, &b, LISP_INTEGER);
		goto do_record_cmp;
	case JIT_F_ADD:
		guard_type(state, &a, LISP_INTEGER);
		guard_type(state, &b, LISP_INTEGER);
		return emit_opt(state, (union Node)
			{ .op = IR_ADD, .ty = LISP_INTEGER, .a = a, .b = b });
	case JIT_F_SUB:
		guard_type(state, &a, LISP_INTEGER);
		if (x.c == 1) return emit_opt(
			state, (union Node){ .op = IR_NEG, .ty = LISP_INTEGER, .a = a });
		guard_type(state, &b, LISP_INTEGER);
		return emit_opt(state, (union Node)
			{ .op = IR_SUB, .ty = LISP_INTEGER, .a = a, .b = b });

	case JIT_F_CONSP:
		guard_type(state, &a, lisp_type(bp[x.a + 2]));
		LispObject result = subr->f(ctx, x.c, bp + x.a + 2);
		return emit_const(state, lisp_type(result), result);
	case JIT_F_CAR: case JIT_F_CDR:
		enum LispType a_ty = NILP(ctx, bp[x.a + 2]) ? LISP_NIL : LISP_PAIR;
		guard_type(state, &a, a_ty);
		if (a_ty == LISP_NIL) return emit_const(state, LISP_NIL, NIL(ctx));
		enum SsaOp proj_op = subr->jit_id == JIT_F_CAR ? IR_CAR : IR_CDR;
		take_snapshot(state);
		return emit_opt(state, (union Node) { .op = proj_op, TY_ANY, .a = a });

	default: unreachable(); case JIT_F_ABORT: nyi(state); case 0:
	}

	take_snapshot(state); // Type guard may get added to return value
	IrRef result = emit(state, (union Node)
		{ .op = IR_CALL, .ty = IR_EFFECTFUL | TY_ANY, .a = ref, .b = x.c });
	for (unsigned i = 0; i < x.c; ++i) {
		IrRef arg = SLOT(state, x.a + 2 + i);
		uint8_t ty = IR_EFFECTFUL | (arg >> REF_TYPE_SHIFT & IR_TYPE);
		emit(state, (union Node) { .op = IR_CALLARG, .ty = ty, .a = arg });
	}
	state->max_slot = x.a; // CALL always uses highest register
	state->need_snapshot = true;
	return result;
}

bool jit_record(struct LispCtx *ctx, struct Instruction *pc, LispObject *bp) {
	struct JitState *state = ctx->jit_state;
	struct Instruction x = (state->pc = pc)[-1];
	IrRef result = 0;
	switch (x.op) {
	case MOV: result = SLOT(state, x.c); break;
	case LOADNIL: result = emit_const(state, LISP_NIL, NIL(ctx)); break;
	case LOADOBJ:
		LispObject obj = *(LispObject *) (pc - x.b);
		result = emit_const(state, lisp_type(obj), obj);
		break;
	case LOADSHORT:
		result = emit_const(state, LISP_INTEGER, TAG_SMI((int16_t) x.b));
		break;
	case GETGLOBAL:
		IrRef sym = emit_const(state, LISP_SYMBOL, *(LispObject *) (pc - x.b));
		take_snapshot(state);
		result = emit_opt(state, (union Node) { .op = IR_GLOAD, TY_ANY, .a = sym });
		break;
	case GETUPVALUE: result = uref(state, bp, x.c); break;
	case JNIL:
		guard_type(state, state->bp + x.a, IR_EFFECTFUL | lisp_type(bp[x.a]));
	case JMP: break;
	case CALL:
		switch (lisp_type(bp[x.a])) {
		case LISP_SUBROUTINE: result = record_subr(ctx, state, bp, x); break;
		case LISP_CLOSURE:
			(state->bp += x.a)[1] = emit_const(state, TY_RET_ADDR, (uintptr_t) pc);
			state->base_offset += x.a;
			state->max_slot = 2 + x.c - 1;
		default: break;
		}
		break;
	case TAILCALL:
		switch (lisp_type(bp[x.a])) {
		case LISP_SUBROUTINE: state->bp[x.a] = record_subr(ctx, state, bp, x); goto do_ret;
		case LISP_CLOSURE:
			if (/* need reload? */ bp[x.a] != *bp) *state->bp = state->bp[x.a];
			for (unsigned i = 0; i < x.c; ++i) SLOT(state, x.a + 2 + i);
			// Move arguments down to current frame
			memmove(state->bp + 2, state->bp + x.a + 2, x.c * sizeof *state->bp);
			state->max_slot = 2 + x.c - 1;
		default: break;
		}
		break;
	case RET: do_ret:
		struct Instruction *npc = (struct Instruction *) bp[1];
		if (!npc) { nyi(state); break; }
		result = state->bp[x.a];
		uint8_t offset = state->max_slot = x.a = npc[-1].a;
		if (state->base_offset) {
			assert(state->base_offset >= offset);
			state->bp -= offset;
			state->base_offset -= offset;
			break;
		}

		if (!bp[-offset + 1]) { nyi(state); break; }
		struct Closure *closure = UNTAG_OBJ(bp[-offset]);
		emit_const(state, LISP_BYTECODE, TAG_OBJ(prototype_chunk(closure->prototype)));
		Ref pc_ref = emit_const(state, TY_RET_ADDR, (uintptr_t) npc);
		take_snapshot(state);
		emit(state, (union Node)
			{ .op = IR_RET, IR_EFFECTFUL | TY_ANY, .a = pc_ref, .b = offset });
		memset(state->bp, 0, offset * sizeof *state->bp); // Clear frame below
		state->need_snapshot = true;
		// Too deep down-recursion?
		for (IrRef ref = state->chain[IR_RET]; ref; ref = IR_GET(state, ref).prev)
			if (!state->parent && IR_GET(state, ref).a == pc_ref) nyi(state);
		break;
	case FHDR:
		struct Prototype *prototype = CONTAINER_OF(pc, struct Prototype, body[1]);
		emit_const(state, LISP_BYTECODE, TAG_OBJ(prototype_chunk(prototype)));
		// TODO Guard on prototype only
		guard_value(state, state->bp, *bp); // Specialize to this function
		if (pc == state->start_pc) {
			enum TraceLink link_type
				= state->base_offset ? TRACE_LINK_UPREC : TRACE_LINK_LOOP;
			struct LispTrace *trace;
			if (UNLIKELY(state->num_traces >= LENGTH(*ctx->traces))
				|| !(trace = assemble_trace(ctx, link_type))) break;
			uint16_t trace_num = state->num_traces++;
			(*ctx->traces)[trace_num] = trace;
			pc[-1] = (struct Instruction) { .op = FHDR_JIT, .b = trace_num };
			return false;
		} else if (prototype->frame_size > LENGTH(state->slots) - state->base_offset)
			nyi(state);
		break;
	case FHDR_JIT:
		if (!state->parent) { nyi(state); break; } // Await side trace
		guard_value(state, state->bp, *bp);
		state->link = (*ctx->traces)[x.b];
		assemble_trace(ctx, TRACE_LINK_ROOT);
		return false;
	default:
		lttng_ust_tracepoint(lisp, record_nyi, x.op);
		nyi(state);
		break;
	}

	if (result) {
		state->max_slot = MAX(state->max_slot, x.a);
		state->bp[x.a] = result;
	}
	if (state->is_aborted) penalize(state);
	return !state->is_aborted;
}

void jit_abort(struct JitState *state) { state->is_aborted = true; }

void jit_flush(struct LispCtx *ctx) {
	for (unsigned i = 0; i < ctx->jit_state->num_traces; ++i) {
		struct LispTrace *trace = (*ctx->traces)[i];
		CONTAINER_OF(trace->start_pc, struct Prototype, body[1])->body->op = FHDR;
		trace_free(trace);
	}
	memset(ctx->traces, 0, sizeof *ctx->traces);
	ctx->jit_state->num_traces = 0;
}

static struct SideExitResult restore_snapshot(struct LispCtx *ctx, uintptr_t *regs) {
	struct LispTrace *trace = ctx->current_trace;
	uint8_t exit_num = *regs;
	union Node *insns = (union Node *) trace->data;
	struct Snapshot *snapshots = (struct Snapshot *) (insns + trace->len),
		*snapshot = snapshots + exit_num;
	struct SnapshotEntry *entries
		= (struct SnapshotEntry *) (snapshots + trace->num_snapshots);
	lttng_ust_tracepoint(lisp, side_exit, trace, exit_num);
	FOR_SNAPSHOT_ENTRIES(snapshot, entries, e) {
		union Node insn = insns[trace->num_consts + e->ref - IR_BIAS];
		ctx->bp[e->slot] = IS_VAR(e->ref)
			? regs[insn.spill_slot ? insn.spill_slot : -insn.reg - 1]
			: insn.v;
	}

	bool should_record = ++snapshot->hotcount >= SIDE_TRACE_THRESHOLD;
	if (should_record) {
		struct JitState *state = ctx->jit_state;
		jit_init(state, NULL);
		state->parent = trace;
		state->side_exit_num = exit_num;
		state->pc = (struct Instruction *) GC_DECOMPRESS(ctx, snapshot->pc) + 1;
		FOR_SNAPSHOT_ENTRIES(snapshot, entries, e) {
			union Node insn = insns[trace->num_consts + e->ref - IR_BIAS];
			state->slots[state->max_slot = e->slot] = IS_VAR(e->ref)
				? emit(state, (union Node)
					{ .op = IR_PLOAD, .ty = e->ty, .a = insn.reg, .b = insn.spill_slot })
				: emit_const(state, e->ty, insn.v);
		}
		state->bp += (state->base_offset = snapshot->base_offset);

		if (snapshot->hotcount >= SIDE_TRACE_THRESHOLD + TRACE_ATTEMPTS
			|| UNLIKELY(trace->root->num_children >= MAX_CHILD)) {
			should_record = false;
			assemble_trace(ctx, TRACE_LINK_INTERPR);
		}
	}

	return (struct SideExitResult) { snapshot->pc, {{ snapshot->base_offset,
				trace->num_spill_slots, should_record }} };
}

struct SideExitResult trace_exec(struct LispCtx *ctx, struct LispTrace *trace) {
	register struct LispCtx *ctx2 __asm__ (STR(REG_LISP_CTX)) = ctx;
	struct SideExitResult result;
	__asm__ volatile goto ("jmp %[f]\n\t"
		".globl jit_unwind_stub\n\t"
		"jit_unwind_stub:\n\t"
		"lea rsp, [rsp+8*rax]\n\t"
		"jmp %l[err]\n\t"
		".p2align 4\n\t"
		".globl side_exit_handler\n\t"
		"side_exit_handler:\n\t"
		// Push all GP registers
		"push rax; push rcx; push rdx; push rbx; push rsp; push rbp; push rsi; push rdi\n\t"
		"mov rdi, " STR(REG_LISP_CTX) "\n\t"
		"lea rsi, [rsp+8*8]\n\t"
		"push r8; push r9; push r10; push r11; push r12; push r13; push r14; push r15\n\t"
		"call %P[inner]\n\t"
		"movzx ecx, dh\n\t"
		"lea rsp, [rsp+8*(16+1+rcx)]\n\t"
		".globl side_exit_interpr\n\t"
		"side_exit_interpr:"
		: "=a" (result.pc), "=d" (result.rdx)
		: "r" (ctx2), [f] "rm" (trace->f), [inner] "i" (restore_snapshot)
		: "rcx", "rbx", "rsi", "rdi",
#if !PRESERVE_FRAME_POINTER
		"rbp",
#endif
		"r8", "r9", "r10", "r11", "r12", "r13", "r14", "cc", "memory", "redzone"
		: err);
	ctx->current_trace = NULL;
	return result;
[[gnu::cold]] err: _Unwind_Resume(result.exception_object); unreachable();
}

void trace_trace(struct GcHeap *heap, bool mark_color, struct LispTrace *trace) {
	if (!trace) return;
	union Node *insns = (union Node *)trace->data;
	for (unsigned i = 0; i < trace->num_consts; ++i)
		if (!IS_SMI(insns[i].v)) gc_pin(heap, mark_color, UNTAG_OBJ(insns[i].v));
	trace_trace(heap, mark_color, trace->next);
}

void trace_free(struct LispTrace *trace) {
	if (!trace) return;
	trace_free(trace->next);
	free(trace);
}
