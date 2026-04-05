# Chess Engine Performance Analysis Report

## Executive Summary

This report analyzes the chess engine in `src/chess/engine/Engine.scala` and related modules, identifying performance bottlenecks and recommending optimizations. The engine currently implements **minimax with alpha-beta pruning** at a fixed **depth 4**, yielding an estimated **~1300-1500 Elo**. The primary goal is to enable deeper search (depth 6-8+) within the same time budget, which would significantly improve playing strength.

---

## Current Architecture Overview

| Component | Implementation | File |
|-----------|---------------|------|
| Board Representation | `Vector[Int]` (64 elements) | `Board.scala` |
| Move Generation | Pseudo-legal + legality filter | `Piece.scala`, `ChessState.scala` |
| Search Algorithm | Minimax + Alpha-Beta | `Engine.scala` |
| Evaluation | Material + Piece-Square Tables | `Engine.scala` |
| Search Depth | Fixed depth 4 | `ChessState.scala:150` |

---

## Bottleneck Analysis

### 1. Board Representation: Immutable `Vector[Int]` (HIGH IMPACT)

**Current:** `Board` uses Scala's immutable `Vector[Int]` with 64 elements. Every `makeMove` call creates a new `Board` via `board.updated(pos, piece)`, which copies the entire underlying trie structure.

**Cost:** Each `Vector.updated()` is O(log32(n)) but carries significant constant overhead due to trie node allocation and GC pressure. At depth 4 with ~35 branching factor, you create **~1.5 million Board objects** per search.

**Recommendation:** Switch to `Array[Int]` with copy-on-write or use a **make/unmake** pattern:

```scala
// Make/unmake pattern avoids allocations entirely
def makeMove(board: Array[Int], move: Move): Unit = { /* mutate in place */ }
def unmakeMove(board: Array[Int], move: Move): Unit = { /* restore previous state */ }
```

**Expected speedup: 2-4x** from reduced allocation and GC pressure.

---

### 2. No Move Ordering (HIGH IMPACT)

**Current:** Moves are evaluated in the order they are generated (`Engine.scala:120`). Alpha-beta pruning efficiency depends critically on examining the best move first.

**Why it matters:** With perfect move ordering, alpha-beta reduces the effective branching factor from ~35 to ~6. Without ordering, you get minimal pruning and evaluate far more nodes than necessary.

**Recommendation:** Sort moves before searching, using this priority:

```
1. PV move (from previous iteration / transposition table)
2. Captures ordered by MVV-LVA (Most Valuable Victim - Least Valuable Attacker)
3. Killer moves (quiet moves that caused beta cutoffs at same depth)
4. History heuristic (moves that historically cause cutoffs)
5. Remaining quiet moves
```

**Minimal implementation** - just sorting captures first gives major gains:

```scala
val orderedMoves = moves.sortBy {
  case Capture(_, _, captured) => -pieceValue(Piece.getPieceBits(captured))
  case _ => 0
}
```

**Expected speedup: 3-10x** depending on ordering quality. This is the single highest-impact change.

---

### 3. No Transposition Table (HIGH IMPACT)

**Current:** Every position is evaluated from scratch, even if the same position was already reached via a different move order (transpositions). The search tree contains massive redundancy.

**Recommendation:** Implement Zobrist hashing + transposition table:

```scala
// Zobrist: assign random 64-bit values to each (piece, square) combination
val zobristTable: Array[Array[Long]] = Array.ofDim(64, 12) // 64 squares x 12 piece types
var hash: Long = 0L

// Incrementally update hash on each move
hash ^= zobristTable(from)(pieceIndex)
hash ^= zobristTable(to)(pieceIndex)

// Store in transposition table
case class TTEntry(hash: Long, depth: Int, score: Int, flag: Int, bestMove: Option[Move])
val tt = new Array[TTEntry](1 << 20) // ~1M entries

// Lookup before searching
val entry = tt((hash & (tt.length - 1)).toInt)
if (entry != null && entry.hash == hash && entry.depth >= depth) {
  // Use cached result based on flag (EXACT, LOWER_BOUND, UPPER_BOUND)
}
```

**Expected speedup: 2-5x** from avoiding redundant evaluation of transposed positions.

---

### 4. No Iterative Deepening (MEDIUM IMPACT)

**Current:** The engine searches at a fixed depth 4 (`ChessState.scala:150`). It has no ability to manage time or incrementally improve its answer.

**Recommendation:** Search depth 1, then 2, then 3, etc., using results from each iteration to inform move ordering in the next:

```scala
def iterativeDeepening(state: ChessState, timeLimitMs: Long): (Int, Option[Move]) = {
  val startTime = System.currentTimeMillis()
  var bestResult: (Int, Option[Move]) = (0, None)

  for (depth <- 1 to MAX_DEPTH) {
    bestResult = search(state, depth)
    if (System.currentTimeMillis() - startTime > timeLimitMs) return bestResult
  }
  bestResult
}
```

**Benefits:**
- Time management: stop when time runs out, always have a move ready
- PV move from depth N-1 provides excellent move ordering for depth N
- Combined with transposition table, overhead of re-searching shallower depths is minimal (~5%)

**Expected benefit:** Enables time-managed search and improves move ordering. Indirect speedup via better pruning.

---

### 5. No Quiescence Search (MEDIUM IMPACT)

**Current:** At depth 0, the engine returns the static evaluation (`Engine.scala:129-131`). This causes the **horizon effect**: the engine can't see a capture just beyond its search depth, leading to wildly inaccurate evaluations.

**Example:** The engine might think it's winning material, but one move beyond the horizon its queen gets captured.

**Recommendation:** At depth 0, continue searching only captures (and checks) until the position is "quiet":

```scala
def quiescence(state: ChessState, alpha: Int, beta: Int): Int = {
  val standPat = evaluatePosition(state.board.board)
  if (standPat >= beta) return beta
  var currentAlpha = math.max(alpha, standPat)

  val captures = state.generateLegalMoves()
    .values.flatMap(_.toList)
    .filter(_.isInstanceOf[Capture])
    .toList
    .sortBy { case Capture(_, _, c) => -pieceValue(Piece.getPieceBits(c)) }

  for (capture <- captures) {
    val updatedState = applyMove(state, capture)
    val score = -quiescence(updatedState, -beta, -currentAlpha)
    if (score >= beta) return beta
    currentAlpha = math.max(currentAlpha, score)
  }
  currentAlpha
}
```

**Expected benefit:** Much more accurate evaluation at leaf nodes, fewer tactical blunders.

---

### 6. Legal Move Generation is Expensive (MEDIUM IMPACT)

**Current:** `generateLegalMoves()` (`ChessState.scala:21-49`) works by:
1. Generating **all** pseudo-legal moves for **all** pieces
2. For **each** pseudo-legal move: making the move, generating **opponent's** pseudo-legal moves, checking if king is attacked

This means every legal move check requires a full opponent move generation pass. For ~35 pseudo-legal moves, that's ~35 full move generations just to filter legality.

**Recommendation:**

**a) Use a targeted `isSquareAttacked()` function** instead of generating all opponent moves:

```scala
def isSquareAttacked(board: Board, square: Int, byWhite: Boolean): Boolean = {
  // Check each attack pattern directly:
  // - Knight attacks from square
  // - Diagonal rays for bishops/queens
  // - Straight rays for rooks/queens
  // - Pawn attacks
  // - King attacks
  // Much faster than generating all moves
}
```

**b) Generate moves lazily** - since alpha-beta prunes many branches, you often don't need all legal moves. Generate moves one at a time and stop when a cutoff occurs.

**Expected speedup: 2-3x** from the `isSquareAttacked` change alone.

---

### 7. Evaluation Function Scans Entire Board (LOW-MEDIUM IMPACT)

**Current:** `evaluatePosition()` (`Engine.scala:186-203`) iterates over all 64 squares and uses `board.exists()` to check for queens (endgame detection), which is another full board scan.

**Recommendation:**

**a) Incremental evaluation:** Maintain a running evaluation score, updated on each make/unmake move:

```scala
var eval: Int = initialEval
// On making a move:
eval -= pieceContribution(movedPiece, fromSquare)
eval += pieceContribution(movedPiece, toSquare)
// On capture:
eval -= pieceContribution(capturedPiece, capturedSquare)
```

**b) Cache queen existence:** Track piece counts incrementally instead of scanning the board with `.exists()` on every evaluation call.

**Expected speedup: 1.5-2x** on evaluation. Since evaluation is called at every leaf node, this compounds.

---

### 8. Excessive Object Allocation in Move Generation (LOW-MEDIUM IMPACT)

**Current:** Move generation creates many intermediate collections:
- `ListBuffer` -> `.toSet` conversions in every generator
- `Map[Int, Set[Move]]` rebuilt on every `generateLegalMoves()` call
- `zipWithIndex`, `flatMap`, `filter` chains create temporary collections

**Recommendation:**
- Use `ArrayBuffer` instead of `ListBuffer` (better cache locality)
- Return `List[Move]` or `Array[Move]` instead of `Set[Move]` (sets have hashing overhead and moves don't need deduplication)
- Avoid `.toList` in the search function (`Engine.scala:120`) - iterate directly

```scala
// Current (Engine.scala:120) - creates intermediate collections
val moves = state.generateLegalMoves().values.flatMap(_.toList).toList

// Better - avoid intermediate allocations
val moves = state.generateLegalMoves().valuesIterator.flatMap(identity).toArray
```

**Expected speedup: 1.3-1.5x** from reduced GC pressure.

---

### 9. `movePiece` Used Inside Search (LOW-MEDIUM IMPACT)

**Current:** The search function (`Engine.scala:145-148`) calls `state.movePiece()` which performs legality validation (checking `legalMoves`, matching promotions, etc.) - work that's already been done since we're iterating legal moves.

```scala
// Current: redundant validation inside search
val updatedState = state.movePiece(
  Board.boardPositionToSquare(move.from),
  Board.boardPositionToSquare(move.to),
  state.board.getPiece(move.from),
  promotionBits)
```

**Recommendation:** Use a direct `applyMove` method that skips validation:

```scala
// Direct application - no redundant legality check
def applyMove(move: Move): ChessState = {
  copy(
    board = board.makeMove(move),
    whiteTurn = !whiteTurn,
    moveStack = moveStack.appended(move)
  )
}
```

**Expected speedup: 1.2-1.5x** by removing redundant work in the hot path.

---

### 10. No Search Extensions or Reductions (LOW IMPACT, HIGH STRENGTH GAIN)

**Recommendation:** Add these proven techniques:

| Technique | Description | Benefit |
|-----------|-------------|---------|
| **Null Move Pruning** | Skip your turn and search at reduced depth. If still >= beta, prune. | Cuts branches by ~30% |
| **Late Move Reductions (LMR)** | Search later moves (likely bad) at reduced depth. Re-search at full depth if promising. | Allows ~2x deeper search |
| **Check Extensions** | When in check, extend search by 1 ply | Avoids missing forced sequences |
| **Delta Pruning** | In quiescence, skip captures that can't possibly raise alpha | Faster quiescence search |

---

## Prioritized Implementation Roadmap

### Phase 1: Quick Wins (Expected: 5-8x speedup, reach depth 5-6)

| Priority | Change | Effort | Impact |
|----------|--------|--------|--------|
| 1 | **Move ordering** (captures first by MVV-LVA) | Small | 3-5x |
| 2 | **Replace `movePiece` with direct `applyMove`** in search | Small | 1.2-1.5x |
| 3 | **Targeted `isSquareAttacked`** instead of full move gen for legality | Medium | 2-3x |

### Phase 2: Major Gains (Expected: 10-20x cumulative, reach depth 6-7)

| Priority | Change | Effort | Impact |
|----------|--------|--------|--------|
| 4 | **Transposition table** with Zobrist hashing | Medium | 2-5x |
| 5 | **Iterative deepening** with PV move ordering | Medium | Better time mgmt + ordering |
| 6 | **Quiescence search** | Medium | Accuracy (fewer blunders) |

### Phase 3: Advanced (Expected: 30-50x cumulative, reach depth 8+)

| Priority | Change | Effort | Impact |
|----------|--------|--------|--------|
| 7 | **Mutable `Array[Int]` board** with make/unmake | Large | 2-4x |
| 8 | **Incremental evaluation** | Medium | 1.5-2x |
| 9 | **Null move pruning + LMR** | Medium | ~2x effective depth |
| 10 | **Bitboard representation** (long-term) | Large | 5-10x move generation |

---

## Estimated Impact Summary

| Metric | Current | After Phase 1 | After Phase 2 | After Phase 3 |
|--------|---------|---------------|---------------|---------------|
| Search Depth | 4 | 5-6 | 6-7 | 8+ |
| Nodes/Second | ~50K | ~200K | ~500K | ~2M+ |
| Estimated Elo | ~1300 | ~1600 | ~1800 | ~2000+ |
| Time per Move | ~2-5s | ~1-3s | ~1-3s (deeper) | ~1-3s (much deeper) |

---

## Conclusion

The engine has a solid foundation with correct move generation (Stockfish-verified) and proper alpha-beta pruning. The biggest gains come from **move ordering** (Phase 1) and **transposition tables** (Phase 2) - these two changes alone can enable 2-3 extra ply of search depth, translating to roughly **+300-500 Elo** improvement. The board representation change (Phase 3) provides a further fundamental speedup but requires more refactoring effort.

Start with move ordering - it's the highest impact-to-effort ratio optimization available.
