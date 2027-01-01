(* pqueue.sml

   Structures and functors for the signatures in pqueue.sig:

     PQueueFromCore  derives a full PQUEUE from the PQUEUE_CORE primitives
     PairingHeap     persistent pairing heap (amortised bounds)
     IntOrder, IntPQueue   the ready-made Int min-queue
     LeftistHeap     persistent leftist heap (worst-case bounds)
     KeyedPQueue     persistent (priority, payload) queue, FIFO among ties
     IndexedHeap     mutable indexed binary heap over any ORDERED priority
     IndexedPQueue   the `real`-priority instance of IndexedHeap

   A pairing heap is either empty or a node holding an element and a list of
   child heaps, each of whose roots is >= the node's element (min-heap order).

     - merge: the smaller root becomes the parent of the larger.
     - insert: merge a singleton.
     - deleteMin: two-pass merge of the children (the pairing step).

   `size` is tracked alongside the tree so it is O(1).  deleteMin's two-pass
   merge recurses once per pair of children of the root, so its depth is half
   the root's child count (n/2 after n ascending inserts); MLton and Poly/ML
   both grow the stack on demand. The unordered traversals and `invariant`
   use an explicit worklist and need no stack.

   References:
     Fredman, Sedgewick, Sleator, Tarjan, "The pairing heap: a new form of
       self-adjusting heap", Algorithmica 1 (1986).
     Okasaki, "Purely Functional Data Structures" (1998): section 3.1
       (leftist heaps), section 5.5 (pairing heaps and why their amortised
       bounds do not survive persistent reuse of an old version).
     Williams, "Algorithm 232: Heapsort", CACM 7 (1964), and Floyd,
       "Algorithm 245: Treesort 3", CACM 7 (1964) (binary heap, bottom-up
       heap construction). *)

(* Everything in PQUEUE that can be written once in terms of the core
   primitives. The result shares the core's queue type. *)
functor PQueueFromCore (C : PQUEUE_CORE)
  : PQUEUE where type Elem.t = C.Elem.t where type queue = C.queue =
struct
  structure Elem = C.Elem
  type queue = C.queue

  val empty = C.empty
  val isEmpty = C.isEmpty
  val size = C.size
  val insert = C.insert
  val findMin = C.findMin
  val deleteMin = C.deleteMin
  val merge = C.merge
  val fromList = C.fromList
  val foldUnordered = C.foldUnordered
  val invariant = C.invariant

  fun findMin' q =
      case findMin q of NONE => raise Empty | SOME x => x

  fun deleteMin' q =
      case deleteMin q of NONE => raise Empty | SOME r => r

  fun meldAll qs = List.foldl (fn (q, acc) => merge (acc, q)) empty qs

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

  (* filter/map go through the ascending drain. That is O(n log n), and it is
     kept because it fixes the order in which EQUAL elements leave the result;
     filterUnordered/mapUnordered are the O(n) forms. *)
  fun filter p q = fromList (List.filter p (toSortedList q))

  fun map f q = fromList (List.map f (toSortedList q))

  fun singleton x = insert (x, empty)

  fun insertList (xs, q) = List.foldl insert q xs

  fun toList q = foldUnordered (op ::) [] q

  exception Stop
  fun exists p q =
      (foldUnordered (fn (x, ()) => if p x then raise Stop else ()) () q; false)
      handle Stop => true

  fun all p q = not (exists (fn x => not (p x)) q)

  fun partition p q =
      let
        val (yes, no) =
            foldUnordered
              (fn (x, (ys, ns)) => if p x then (x :: ys, ns) else (ys, x :: ns))
              ([], []) q
      in (fromList yes, fromList no) end

  fun filterUnordered p q =
      fromList (foldUnordered (fn (x, acc) => if p x then x :: acc else acc) [] q)

  fun mapUnordered f q =
      fromList (foldUnordered (fn (x, acc) => f x :: acc) [] q)

  fun takeWhileMin p q =
      let
        fun loop (q, acc) =
            case deleteMin q of
                NONE => (List.rev acc, q)
              | SOME (x, q') =>
                  if p x then loop (q', x :: acc) else (List.rev acc, q)
      in loop (q, []) end

  fun dropMin k q =
      if k <= 0 then q
      else if k >= size q then empty
      else (case deleteMin q of
                NONE => q
              | SOME (_, q') => dropMin (k - 1) q')

  fun compare (a, b) =
      case (deleteMin a, deleteMin b) of
          (NONE, NONE) => EQUAL
        | (NONE, SOME _) => LESS
        | (SOME _, NONE) => GREATER
        | (SOME (x, a'), SOME (y, b')) =>
            (case Elem.compare (x, y) of
                 EQUAL => compare (a', b')
               | ord => ord)

  fun equal (a, b) = size a = size b andalso compare (a, b) = EQUAL
end

functor PairingHeap (O : ORDERED) :> PQUEUE where type Elem.t = O.t =
struct
  structure Core =
  struct
    structure Elem = O

    datatype tree = E | T of O.t * tree list
    (* queue carries the tree and its size *)
    type queue = int * tree

    val empty : queue = (0, E)
    fun isEmpty ((n, _) : queue) = n = 0
    fun size ((n, _) : queue) = n

    fun le (a, b) = case O.compare (a, b) of GREATER => false | _ => true

    fun mergeT (h, E) = h
      | mergeT (E, h) = h
      | mergeT (h1 as T (x, xs), h2 as T (y, ys)) =
          if le (x, y) then T (x, h2 :: xs)
          else T (y, h1 :: ys)

    fun insert (x, (n, t)) = (n + 1, mergeT (T (x, []), t))

    fun findMin (_, E) = NONE
      | findMin (_, T (x, _)) = SOME x

    (* two-pass pairing merge of a child list *)
    fun mergePairs [] = E
      | mergePairs [h] = h
      | mergePairs (h1 :: h2 :: rest) =
          mergeT (mergeT (h1, h2), mergePairs rest)

    fun deleteMin (_, E) = NONE
      | deleteMin (n, T (x, children)) =
          SOME (x, (n - 1, mergePairs children))

    fun merge ((n1, t1), (n2, t2)) = (n1 + n2, mergeT (t1, t2))

    fun fromList xs = List.foldl (fn (x, q) => insert (x, q)) empty xs

    (* Pre-order walk with a worklist of child lists: n descending inserts
       build a chain n deep, so recursion on the tree is not an option. *)
    fun foldUnordered f acc ((_, t) : queue) =
        let
          fun go ([], a) = a
            | go ([] :: rest, a) = go (rest, a)
            | go ((E :: ts) :: rest, a) = go (ts :: rest, a)
            | go ((T (x, cs) :: ts) :: rest, a) = go (cs :: ts :: rest, f (x, a))
        in go ([[t]], acc) end

    (* Work items are (parent element, its children). E is legal only as the
       whole tree of the empty queue, never as a child. *)
    fun invariant ((n, t) : queue) =
        let
          fun go ([], count) = count = n
            | go ((_, []) :: rest, count) = go (rest, count)
            | go ((_, E :: _) :: _, _) = false
            | go ((parent, T (x, cs) :: ts) :: rest, count) =
                le (parent, x)
                andalso go ((x, cs) :: (parent, ts) :: rest, count + 1)
        in
          case t of
              E => n = 0
            | T (x, cs) => go ([(x, cs)], 1)
        end
  end

  structure Derived = PQueueFromCore (Core)
  open Derived
end

(* Convenience instance for the common Int min-queue case. *)
structure IntOrder : ORDERED =
struct
  type t = int
  val compare = Int.compare
end

structure IntPQueue = PairingHeap (IntOrder)

(* Leftist heap, Okasaki section 3.1. Each node stores its rank (the length
   of its right spine); the rank of a left child is never below that of its
   right sibling, so right spines have at most floor (log2 (n + 1)) nodes and
   merge, which walks only right spines, is O(log n) in the worst case. No
   operation restructures an old version to pay for a later one, so the
   bounds hold however versions are reused. *)
functor LeftistHeap (O : ORDERED) :> PQUEUE where type Elem.t = O.t =
struct
  structure Core =
  struct
    structure Elem = O

    datatype heap = E | T of int * O.t * heap * heap
    type queue = int * heap

    val empty : queue = (0, E)
    fun isEmpty ((n, _) : queue) = n = 0
    fun size ((n, _) : queue) = n

    fun le (a, b) = case O.compare (a, b) of GREATER => false | _ => true

    fun rank E = 0
      | rank (T (r, _, _, _)) = r

    fun makeT (x, a, b) =
        if rank a >= rank b then T (rank b + 1, x, a, b)
        else T (rank a + 1, x, b, a)

    (* Recursion depth is bounded by the two right spines: O(log n). *)
    fun mergeH (h, E) = h
      | mergeH (E, h) = h
      | mergeH (h1 as T (_, x, a1, b1), h2 as T (_, y, a2, b2)) =
          if le (x, y) then makeT (x, a1, mergeH (b1, h2))
          else makeT (y, a2, mergeH (h1, b2))

    fun insert (x, (n, h)) = (n + 1, mergeH (T (1, x, E, E), h))

    fun findMin (_, E) = NONE
      | findMin (_, T (_, x, _, _)) = SOME x

    fun deleteMin (_, E) = NONE
      | deleteMin (n, T (_, x, a, b)) = SOME (x, (n - 1, mergeH (a, b)))

    fun merge ((n1, h1), (n2, h2)) = (n1 + n2, mergeH (h1, h2))

    (* O(n): merge singletons pairwise in rounds (Okasaki exercise 3.3). *)
    fun fromList xs =
        let
          fun count ([], n, hs) = (n, hs)
            | count (x :: rest, n, hs) = count (rest, n + 1, T (1, x, E, E) :: hs)
          fun round ([], acc) = acc
            | round ([h], acc) = h :: acc
            | round (h1 :: h2 :: rest, acc) = round (rest, mergeH (h1, h2) :: acc)
          fun rounds [] = E
            | rounds [h] = h
            | rounds hs = rounds (round (hs, []))
          val (n, hs) = count (xs, 0, [])
        in
          (n, rounds hs)
        end

    (* The left spine can be n long, so walk with a worklist. *)
    fun foldUnordered f acc ((_, h) : queue) =
        let
          fun go ([], a) = a
            | go (E :: rest, a) = go (rest, a)
            | go (T (_, x, l, r) :: rest, a) = go (l :: r :: rest, f (x, a))
        in go ([h], acc) end

    (* Work items are (parent element, subtree). *)
    fun invariant ((n, h) : queue) =
        let
          fun node (r, l, rt) = rank l >= rank rt andalso r = rank rt + 1
          fun go ([], count) = count = n
            | go ((_, E) :: rest, count) = go (rest, count)
            | go ((parent, T (r, x, l, rt)) :: rest, count) =
                le (parent, x) andalso node (r, l, rt)
                andalso go ((x, l) :: (x, rt) :: rest, count + 1)
        in
          case h of
              E => n = 0
            | T (r, x, l, rt) =>
                node (r, l, rt) andalso go ([(x, l), (x, rt)], 1)
        end
  end

  structure Derived = PQueueFromCore (Core)
  open Derived
end

(* Pairing heap of (priority, stamp, payload) nodes ordered by priority and
   then by stamp. Stamps are handed out in increasing order by `insert`, so
   equal priorities leave first-in first-out. *)
functor KeyedPQueue (P : ORDERED) :> KEYED_PQUEUE where type Prio.t = P.t =
struct
  structure Prio = P

  datatype 'a tree = E | T of P.t * LargeInt.int * 'a * 'a tree list
  type 'a queue = { n : int, next : LargeInt.int, tree : 'a tree }

  val zero : LargeInt.int = 0
  val one : LargeInt.int = 1

  val empty : 'a queue = { n = 0, next = 0, tree = E }
  fun isEmpty ({ n, ... } : 'a queue) = n = 0
  fun size ({ n, ... } : 'a queue) = n

  fun le (p1, s1 : LargeInt.int, p2, s2) =
      case P.compare (p1, p2) of
          LESS => true
        | GREATER => false
        | EQUAL => s1 <= s2

  fun mergeT (h, E) = h
    | mergeT (E, h) = h
    | mergeT (h1 as T (p1, s1, v1, xs), h2 as T (p2, s2, v2, ys)) =
        if le (p1, s1, p2, s2) then T (p1, s1, v1, h2 :: xs)
        else T (p2, s2, v2, h1 :: ys)

  (* two-pass pairing merge of a child list, as in PairingHeap *)
  fun mergePairs [] = E
    | mergePairs [h] = h
    | mergePairs (h1 :: h2 :: rest) =
        mergeT (mergeT (h1, h2), mergePairs rest)

  fun insert (p, v, { n, next, tree } : 'a queue) : 'a queue =
      { n = n + 1, next = next + one, tree = mergeT (T (p, next, v, []), tree) }

  fun singleton (p, v) = insert (p, v, empty)

  fun insertList (pvs, q) = List.foldl (fn ((p, v), q) => insert (p, v, q)) q pvs

  fun fromList pvs = insertList (pvs, empty)

  fun findMin ({ tree = E, ... } : 'a queue) = NONE
    | findMin { tree = T (p, _, v, _), ... } = SOME (p, v)

  fun findMin' q =
      case findMin q of NONE => raise Empty | SOME r => r

  fun deleteMin ({ tree = E, ... } : 'a queue) = NONE
    | deleteMin { n, next, tree = T (p, _, v, children) } =
        SOME (p, v, { n = n - 1, next = next, tree = mergePairs children })

  fun deleteMin' q =
      case deleteMin q of NONE => raise Empty | SOME r => r

  fun toSortedList q =
      let
        fun loop (q, acc) =
            case deleteMin q of
                NONE => List.rev acc
              | SOME (p, v, q') => loop (q', (p, v) :: acc)
      in loop (q, []) end

  fun foldl f acc q =
      let
        fun loop (q, a) =
            case deleteMin q of
                NONE => a
              | SOME (p, v, q') => loop (q', f (p, v, a))
      in loop (q, acc) end

  fun takeMin k q =
      let
        fun loop (i, q, acc) =
            if i <= 0 then (List.rev acc, q)
            else case deleteMin q of
                     NONE => (List.rev acc, q)
                   | SOME (p, v, q') => loop (i - 1, q', (p, v) :: acc)
      in loop (k, q, []) end

  fun takeWhileMin pred q =
      let
        fun loop (q, acc) =
            case deleteMin q of
                NONE => (List.rev acc, q)
              | SOME (p, v, q') =>
                  if pred (p, v) then loop (q', (p, v) :: acc)
                  else (List.rev acc, q)
      in loop (q, []) end

  (* Pre-order walk over the nodes with a worklist of child lists. *)
  fun foldNodes f acc tree =
      let
        fun go ([], a) = a
          | go ([] :: rest, a) = go (rest, a)
          | go ((E :: ts) :: rest, a) = go (ts :: rest, a)
          | go ((T (p, s, v, cs) :: ts) :: rest, a) =
              go (cs :: ts :: rest, f (p, s, v, a))
      in go ([[tree]], acc) end

  fun toList ({ tree, ... } : 'a queue) =
      foldNodes (fn (p, _, v, acc) => (p, v) :: acc) [] tree

  exception Stop
  fun exists pred ({ tree, ... } : 'a queue) =
      (foldNodes (fn (p, _, v, ()) => if pred (p, v) then raise Stop else ())
                 () tree;
       false)
      handle Stop => true

  (* Rebuild from single nodes that keep their stamps, one O(1) mergeT each,
     so the FIFO order among equal priorities carries over. The function is
     applied in foldNodes order (pre-order over the tree), which is not the
     priority order. *)
  fun map f ({ n, next, tree } : 'a queue) : 'b queue =
      { n = n, next = next
      , tree = foldNodes (fn (p, s, v, acc) => mergeT (T (p, s, f v, []), acc))
                         E tree }

  fun filter pred ({ next, tree, ... } : 'a queue) : 'a queue =
      let
        val (n, tree) =
            foldNodes
              (fn (p, s, v, (n, acc)) =>
                  if pred (p, v) then (n + 1, mergeT (T (p, s, v, []), acc))
                  else (n, acc))
              (0, E) tree
      in { n = n, next = next, tree = tree } end

  fun invariant ({ n, next, tree } : 'a queue) =
      let
        fun stampOk (s : LargeInt.int) = s >= zero andalso s < next
        (* strictly below: a child never ties with its parent *)
        fun below (p1, s1, p2, s2 : LargeInt.int) =
            le (p1, s1, p2, s2) andalso s1 <> s2
        fun go ([], count) = count = n
          | go ((_, _, []) :: rest, count) = go (rest, count)
          | go ((_, _, E :: _) :: _, _) = false
          | go ((pp, ps, T (p, s, _, cs) :: ts) :: rest, count) =
              stampOk s andalso below (pp, ps, p, s)
              andalso go ((p, s, cs) :: (pp, ps, ts) :: rest, count + 1)
      in
        case tree of
            E => n = 0
          | T (p, s, _, cs) => stampOk s andalso go ([(p, s, cs)], 1)
      end
end

(* Integer-indexed binary heap with decrease-key, backed by mutable arrays.
   `heap` holds key ids in heap order; `pos.(k)` is the index of key k in
   `heap` (or ~1 if absent); `prio.(k)` is key k's current priority.

   A generic priority type has no default value to fill an array with, so the
   priority array starts empty and is allocated at the first insert, filled
   with that first priority. That priority is also kept in `fill` and written
   over the slot of every key that leaves the queue, so the queue holds on to
   no priority of an absent key other than that one value.

   Every operation makes all of its P.compare calls before its first write
   ("find where the key comes to rest", then "move it there"), so an order
   that raises leaves the queue exactly as it was. The comparisons are the
   ones the textbook swapping sift would make, in the same order. *)
functor IndexedHeap (P : ORDERED) :> INDEXED_PQUEUE where type prio = P.t =
struct
  type prio = P.t

  type t = { cap   : int
           , n     : int ref
           , heap  : int array          (* heap order -> key *)
           , pos   : int array          (* key -> heap index, ~1 if absent *)
           , prio  : P.t array ref      (* key -> priority *)
           , fill  : P.t option ref }   (* value for the slots of absent keys *)

  fun make cap : t =
    if cap < 0 then raise Subscript
    else { cap = cap
         , n = ref 0
         , heap = Array.array (cap, 0)
         , pos = Array.array (cap, ~1)
         , prio = ref (Array.fromList [])
         , fill = ref NONE }

  fun capacity ({ cap, ... } : t) = cap
  fun size ({ n, ... } : t) = !n
  fun isEmpty q = size q = 0

  fun contains ({ cap, pos, ... } : t) k =
    k >= 0 andalso k < cap andalso Array.sub (pos, k) >= 0

  fun priority (q as { prio, ... } : t) k =
    if contains q k then SOME (Array.sub (!prio, k)) else NONE

  fun lt (a, b) = case P.compare (a, b) of LESS => true | _ => false

  (* priority of the key in heap slot i *)
  fun prioAt ({ heap, prio, ... } : t) i =
    Array.sub (!prio, Array.sub (heap, i))

  (* ---- phase 1: comparisons only, no writes ---- *)

  (* The slot at which a key of priority p, entering at slot i, comes to rest
     when sifted up. Reads only the ancestors of i. *)
  fun upTarget q (i, p) =
    if i = 0 then 0
    else
      let val parent = (i - 1) div 2
      in if lt (p, prioAt q parent) then upTarget q (parent, p) else i end

  (* The same for sifting down in a heap of sz slots. Reads only the
     descendants of i that lie below sz. *)
  fun downTarget q (i, p, sz) =
    let
      val l = 2 * i + 1
      val r = l + 1
      val s = if l < sz andalso lt (prioAt q l, p) then l else i
      val s = if r < sz
                 andalso lt (prioAt q r, if s = i then p else prioAt q l)
              then r else s
    in
      if s = i then i else downTarget q (s, p, sz)
    end

  (* ---- phase 2: writes only, no comparisons ---- *)

  fun put ({ heap, pos, ... } : t) (i, k) =
    (Array.update (heap, i, k); Array.update (pos, k, i))

  (* Slot i is free and j is i or one of its ancestors: step the keys on the
     path down one level each and put k in slot j. *)
  fun commitUp (q as { heap, ... } : t) (i, j, k) =
    if i = j then put q (j, k)
    else
      let val parent = (i - 1) div 2
      in put q (i, Array.sub (heap, parent)); commitUp q (parent, j, k) end

  (* Slot i is free and j is i or one of its descendants: put k in slot j and
     step the keys on the path up one level each, working from the bottom. *)
  fun commitDown (q as { heap, ... } : t) (i, j, k) =
    let
      fun go (c, carry) =
        if c = i then put q (c, carry)
        else
          let val here = Array.sub (heap, c)
          in put q (c, carry); go ((c - 1) div 2, here) end
    in go (j, k) end

  (* Store p for key k, allocating the priority array on first use. *)
  fun setPrio ({ cap, prio, fill, ... } : t) (k, p) =
    case !fill of
        NONE => (prio := Array.array (cap, p); fill := SOME p)
      | SOME _ => Array.update (!prio, k, p)

  (* Key k has left the queue: forget it and stop referring to its priority. *)
  fun release ({ pos, prio, fill, ... } : t) k =
    ( Array.update (pos, k, ~1)
    ; case !fill of
          SOME f => Array.update (!prio, k, f)
        | NONE => () )

  fun insert (q as { cap, n, pos, prio, ... } : t) k p =
    if k < 0 orelse k >= cap then raise Subscript
    else if Array.sub (pos, k) >= 0 then
      (* already present: reset its priority and restore heap order *)
      let
        val i = Array.sub (pos, k)
      in
        if lt (p, Array.sub (!prio, k)) then
          let val j = upTarget q (i, p)
          in Array.update (!prio, k, p); commitUp q (i, j, k) end
        else
          let val j = downTarget q (i, p, !n)
          in Array.update (!prio, k, p); commitDown q (i, j, k) end
      end
    else
      let
        val i = !n
        val j = upTarget q (i, p)
      in
        setPrio q (k, p);
        n := i + 1;
        commitUp q (i, j, k)
      end

  fun decreaseKey (q as { pos, prio, ... } : t) k p =
    if not (contains q k) then ()
    else if lt (p, Array.sub (!prio, k)) then
      let
        val i = Array.sub (pos, k)
        val j = upTarget q (i, p)
      in
        Array.update (!prio, k, p); commitUp q (i, j, k)
      end
    else ()

  fun peekMin ({ n, heap, prio, ... } : t) =
    if !n = 0 then NONE
    else let val k = Array.sub (heap, 0) in SOME (k, Array.sub (!prio, k)) end

  (* The key in the last slot takes the root's place and is sifted down. *)
  fun deleteMin (q as { n, heap, prio, ... } : t) =
    if !n = 0 then NONE
    else
      let
        val k = Array.sub (heap, 0)
        val p = Array.sub (!prio, k)
        val last = !n - 1
      in
        if last = 0 then (n := 0; release q k)
        else
          let
            val m = Array.sub (heap, last)
            val j = downTarget q (0, Array.sub (!prio, m), last)
          in
            n := last; release q k; commitDown q (0, j, m)
          end;
        SOME (k, p)
      end

  (* The key in the last slot takes k's place; it may have to travel either
     way, since it comes from a different subtree. *)
  fun remove (q as { n, heap, pos, prio, ... } : t) k =
    if not (contains q k) then NONE
    else
      let
        val i = Array.sub (pos, k)
        val p = Array.sub (!prio, k)
        val last = !n - 1
      in
        if i = last then (n := last; release q k)
        else
          let
            val m = Array.sub (heap, last)
            val mp = Array.sub (!prio, m)
            val up = upTarget q (i, mp)
            val down = if up = i then downTarget q (i, mp, last) else i
          in
            n := last;
            release q k;
            if up <> i then commitUp q (i, up, m) else commitDown q (i, down, m)
          end;
        SOME p
      end

  (* The priority array is kept, so the next insert does not pay for a new
     one; the slots of the removed keys are overwritten with `fill`. *)
  fun clear (q as { n, heap, ... } : t) =
    let
      fun loop i =
        if i >= !n then ()
        else (release q (Array.sub (heap, i)); loop (i + 1))
    in
      loop 0;
      n := 0
    end

  fun toList ({ n, heap, prio, ... } : t) =
    let
      fun loop (i, acc) =
        if i < 0 then acc
        else let val k = Array.sub (heap, i)
             in loop (i - 1, (k, Array.sub (!prio, k)) :: acc) end
    in loop (!n - 1, []) end

  (* Floyd's bottom-up construction: place the keys in arrival order, then
     sift down every internal node from the last one to the root. *)
  fun fromList cap kps =
    let
      val q as { n, heap, pos, prio, ... } = make cap
      fun place (k, p) =
        if k < 0 orelse k >= cap then raise Subscript
        else if Array.sub (pos, k) >= 0 then Array.update (!prio, k, p)
        else
          let val i = !n in
            Array.update (heap, i, k);
            Array.update (pos, k, i);
            setPrio q (k, p);
            n := i + 1
          end
      fun heapify i =
        if i < 0 then ()
        else
          let
            val k = Array.sub (heap, i)
            val j = downTarget q (i, Array.sub (!prio, k), !n)
          in
            commitDown q (i, j, k); heapify (i - 1)
          end
    in
      List.app place kps;
      heapify (!n div 2 - 1);
      q
    end

  fun invariant (q as { cap, n, heap, pos, ... } : t) =
    let
      val sz = !n
      fun slots i =
        i >= sz orelse
        (let val k = Array.sub (heap, i)
         in k >= 0 andalso k < cap andalso Array.sub (pos, k) = i
            andalso (i = 0
                     orelse not (lt (prioAt q i, prioAt q ((i - 1) div 2))))
         end andalso slots (i + 1))
      fun present (k, count) =
        if k >= cap then count
        else present (k + 1, if Array.sub (pos, k) >= 0 then count + 1 else count)
    in
      sz >= 0 andalso sz <= cap andalso slots 0 andalso present (0, 0) = sz
    end
end

(* The `real`-priority instance. Reals are compared with `<` and `>` rather
   than Real.compare, which raises IEEEReal.Unordered on a NaN; a NaN offered
   to decreaseKey therefore compares as "not smaller" and is ignored, and
   insert/fromList reject NaN outright so that none is ever stored. *)
local
  structure RealPrio : ORDERED =
  struct
    type t = real
    fun compare (a : real, b) =
      if a < b then LESS else if a > b then GREATER else EQUAL
  end
  structure H = IndexedHeap (RealPrio)
in
  structure IndexedPQueue :> INDEXED_PQUEUE where type prio = real =
  struct
    open H

    fun insert q k p =
      if k < 0 orelse k >= H.capacity q then raise Subscript
      (* NaN compares false with everything, which would block siftUp/siftDown *)
      else if Real.isNan p then raise Domain
      else H.insert q k p

    fun fromList cap kps =
      let
        fun checkOne (k, p) =
          if k < 0 orelse k >= cap then raise Subscript
          else if Real.isNan p then raise Domain
          else ()
      in
        if cap < 0 then raise Subscript else ();
        List.app checkOne kps;
        H.fromList cap kps
      end
  end
end
