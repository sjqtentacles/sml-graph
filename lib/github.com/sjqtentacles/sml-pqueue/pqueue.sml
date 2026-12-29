(* pqueue.sml

   PairingHeap functor implementing PQUEUE, plus a convenience IntPQueue
   instance ordered by Int.compare.

   A pairing heap is either empty or a node holding an element and a list of
   child heaps, each of whose roots is >= the node's element (min-heap order).

     - merge: the smaller root becomes the parent of the larger.
     - insert: merge a singleton.
     - deleteMin: two-pass merge of the children (the pairing step).

   `size` is tracked alongside the tree so it is O(1).  deleteMin's two-pass
   merge is written with an explicit accumulator so it does not rely on
   non-tail recursion over the child list. *)

functor PairingHeap (O : ORDERED) :> PQUEUE where type Elem.t = O.t =
struct
  structure Elem = O

  datatype tree = E | T of O.t * tree list
  (* queue carries the tree and its size *)
  type queue = int * tree

  val empty : queue = (0, E)
  fun isEmpty (n, _) = n = 0
  fun size (n, _) = n

  fun le (a, b) = case O.compare (a, b) of GREATER => false | _ => true

  fun mergeT (h, E) = h
    | mergeT (E, h) = h
    | mergeT (h1 as T (x, xs), h2 as T (y, ys)) =
        if le (x, y) then T (x, h2 :: xs)
        else T (y, h1 :: ys)

  fun insert (x, (n, t)) = (n + 1, mergeT (T (x, []), t))

  fun findMin (_, E) = NONE
    | findMin (_, T (x, _)) = SOME x

  fun findMin' (_, E) = raise Empty
    | findMin' (_, T (x, _)) = x

  (* two-pass pairing merge of a child list *)
  fun mergePairs [] = E
    | mergePairs [h] = h
    | mergePairs (h1 :: h2 :: rest) =
        mergeT (mergeT (h1, h2), mergePairs rest)

  fun deleteMin (_, E) = NONE
    | deleteMin (n, T (x, children)) =
        SOME (x, (n - 1, mergePairs children))

  fun deleteMin' (_, E) = raise Empty
    | deleteMin' (n, T (x, children)) = (x, (n - 1, mergePairs children))

  fun merge ((n1, t1), (n2, t2)) = (n1 + n2, mergeT (t1, t2))

  fun meldAll qs = List.foldl (fn (q, acc) => merge (acc, q)) empty qs

  fun fromList xs = List.foldl (fn (x, q) => insert (x, q)) empty xs

  fun toSortedList q =
      let
        fun loop (q, acc) =
            case deleteMin q of
                NONE => List.rev acc
              | SOME (x, q') => loop (q', x :: acc)
      in loop (q, []) end

  fun takeMin k q =
      let
        fun loop (0, q, acc) = (List.rev acc, q)
          | loop (i, q, acc) =
              case deleteMin q of
                  NONE => (List.rev acc, q)
                | SOME (x, q') => loop (i - 1, q', x :: acc)
      in
        if k <= 0 then ([], q) else loop (k, q, [])
      end

  fun foldl f acc q =
      let
        fun loop (q, a) =
            case deleteMin q of
                NONE => a
              | SOME (x, q') => loop (q', f (x, a))
      in loop (q, acc) end

  fun filter p q = fromList (List.filter p (toSortedList q))

  fun map f q = fromList (List.map f (toSortedList q))
end

(* Convenience instance for the common Int min-queue case. *)
structure IntOrder : ORDERED =
struct
  type t = int
  val compare = Int.compare
end

structure IntPQueue = PairingHeap (IntOrder)

(* Integer-indexed binary heap with decrease-key, backed by mutable arrays.
   `heap` holds key ids in heap order; `pos.(k)` is the index of key k in
   `heap` (or ~1 if absent); `prio.(k)` is key k's current priority. *)
structure IndexedPQueue :> INDEXED_PQUEUE =
struct
  type t = { cap   : int
           , n     : int ref
           , heap  : int array        (* heap order -> key *)
           , pos   : int array        (* key -> heap index, ~1 if absent *)
           , prio  : real array }      (* key -> priority *)

  fun make cap =
    if cap < 0 then raise Subscript
    else { cap = cap
         , n = ref 0
         , heap = Array.array (cap, 0)
         , pos = Array.array (cap, ~1)
         , prio = Array.array (cap, 0.0) }

  fun size ({ n, ... } : t) = !n
  fun isEmpty q = size q = 0

  fun contains ({ cap, pos, ... } : t) k =
    k >= 0 andalso k < cap andalso Array.sub (pos, k) >= 0

  fun priority (q as { prio, ... } : t) k =
    if contains q k then SOME (Array.sub (prio, k)) else NONE

  fun less ({ heap, prio, ... } : t) (i, j) =
    Real.< (Array.sub (prio, Array.sub (heap, i)),
            Array.sub (prio, Array.sub (heap, j)))

  fun swap ({ heap, pos, ... } : t) (i, j) =
    let
      val ki = Array.sub (heap, i)
      val kj = Array.sub (heap, j)
    in
      Array.update (heap, i, kj);
      Array.update (heap, j, ki);
      Array.update (pos, kj, i);
      Array.update (pos, ki, j)
    end

  fun siftUp q i =
    if i = 0 then ()
    else
      let val parent = (i - 1) div 2
      in if less q (i, parent) then (swap q (i, parent); siftUp q parent)
         else ()
      end

  fun siftDown (q as { n, ... } : t) i =
    let
      val sz = !n
      val l = 2 * i + 1
      val r = 2 * i + 2
      val smallest = if l < sz andalso less q (l, i) then l else i
      val smallest = if r < sz andalso less q (r, smallest) then r else smallest
    in
      if smallest <> i then (swap q (i, smallest); siftDown q smallest)
      else ()
    end

  fun insert (q as { cap, n, heap, pos, prio } : t) k p =
    if k < 0 orelse k >= cap then raise Subscript
    (* NaN compares false with everything, which would block siftUp/siftDown *)
    else if Real.isNan p then raise Domain
    else if Array.sub (pos, k) >= 0 then
      (* already present: reset its priority and restore heap order *)
      let
        val old = Array.sub (prio, k)
        val () = Array.update (prio, k, p)
        val i = Array.sub (pos, k)
      in
        if Real.< (p, old) then siftUp q i else siftDown q i
      end
    else
      let val i = !n in
        Array.update (heap, i, k);
        Array.update (pos, k, i);
        Array.update (prio, k, p);
        n := i + 1;
        siftUp q i
      end

  fun decreaseKey (q as { pos, prio, ... } : t) k p =
    if not (contains q k) then ()
    else if Real.< (p, Array.sub (prio, k)) then
      (Array.update (prio, k, p); siftUp q (Array.sub (pos, k)))
    else ()

  fun peekMin (q as { n, heap, prio, ... } : t) =
    if !n = 0 then NONE
    else let val k = Array.sub (heap, 0) in SOME (k, Array.sub (prio, k)) end

  fun deleteMin (q as { n, heap, pos, prio, ... } : t) =
    if !n = 0 then NONE
    else
      let
        val k = Array.sub (heap, 0)
        val p = Array.sub (prio, k)
        val last = !n - 1
      in
        swap q (0, last);
        Array.update (pos, k, ~1);
        n := last;
        if last > 0 then siftDown q 0 else ();
        SOME (k, p)
      end
end

