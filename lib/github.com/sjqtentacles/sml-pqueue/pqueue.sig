(* pqueue.sig

   Priority queues (min-heaps) parameterised over an ordering.

     ORDERED         an element type with a total order
     PQUEUE          persistent priority queue of ordered elements
                     (PairingHeap, LeftistHeap, PQueueFromCore)
     PQUEUE_CORE     the ten primitives from which PQueueFromCore derives a
                     full PQUEUE
     KEYED_PQUEUE    persistent queue of (priority, payload) pairs, FIFO among
                     equal priorities (KeyedPQueue)
     INDEXED_PQUEUE  mutable binary heap over int keys [0, n) with
                     decreaseKey (IndexedHeap, IndexedPQueue)

   The queues are min-queues: `findMin`/`deleteMin` return the element that is
   smallest under `Elem.compare`. A max-queue (or any other priority order) is
   obtained simply by instantiating the functor with a different ordering --
   see the README. Duplicate elements (equal under `compare`) are kept; the
   queue is a multiset. The order in which elements that compare EQUAL leave a
   PQUEUE is unspecified (use KEYED_PQUEUE when it matters).

   All PQUEUE and KEYED_PQUEUE operations are persistent: updates return a new
   queue and leave the argument unchanged. *)

signature ORDERED =
sig
  type t
  val compare : t * t -> order
end

signature PQUEUE =
sig
  structure Elem : ORDERED
  type queue

  val empty     : queue
  val isEmpty   : queue -> bool
  val size      : queue -> int

  val insert    : Elem.t * queue -> queue

  (* Smallest element under Elem.compare, or NONE if empty. *)
  val findMin   : queue -> Elem.t option
  (* Like findMin/deleteMin but raise Empty on an empty queue. *)
  val findMin'   : queue -> Elem.t
  val deleteMin' : queue -> Elem.t * queue
  (* Smallest element paired with the queue minus that element, or NONE. *)
  val deleteMin : queue -> (Elem.t * queue) option

  (* Meld two queues. *)
  val merge     : queue * queue -> queue
  (* Meld a list of queues into one. *)
  val meldAll   : queue list -> queue

  val fromList    : Elem.t list -> queue
  (* Elements in ascending (priority) order. *)
  val toSortedList : queue -> Elem.t list

  (* The `n` smallest elements (ascending), paired with the queue with those
     removed. `takeMin n q` with n >= size returns (toSortedList q, empty). *)
  val takeMin   : int -> queue -> Elem.t list * queue

  (* Fold over the elements in ascending (priority) order. *)
  val foldl     : (Elem.t * 'a -> 'a) -> 'a -> queue -> 'a
  (* Keep only the elements satisfying the predicate. *)
  val filter    : (Elem.t -> bool) -> queue -> queue
  (* Map every element through `f`. Because the element type is fixed by the
     ordering, the result is the same element type; the heap is rebuilt so the
     min-order is restored under the (possibly reordered) mapped values. *)
  val map       : (Elem.t -> Elem.t) -> queue -> queue

  (* ---- construction conveniences ---- *)

  (* A one-element queue. *)
  val singleton  : Elem.t -> queue
  (* Insert every element of the list (left to right). *)
  val insertList : Elem.t list * queue -> queue

  (* ---- O(n) unordered traversal ----

     These visit every element once without draining the queue, so they cost
     O(n) instead of the O(n log n) of the ascending `foldl`/`toSortedList`.
     The visiting order is unspecified (but deterministic: the same queue
     value always gives the same order). *)

  val toList        : queue -> Elem.t list
  val foldUnordered : (Elem.t * 'a -> 'a) -> 'a -> queue -> 'a
  (* Short-circuit on the first witness / counter-example. *)
  val exists        : (Elem.t -> bool) -> queue -> bool
  val all           : (Elem.t -> bool) -> queue -> bool
  (* (elements satisfying the predicate, the others), in O(n). *)
  val partition     : (Elem.t -> bool) -> queue -> queue * queue
  (* O(n) forms of `filter` and `map`. They hold the same multiset as
     `filter`/`map`, but elements that compare EQUAL may leave the result in a
     different order than they leave the result of `filter`/`map`. *)
  val filterUnordered : (Elem.t -> bool) -> queue -> queue
  val mapUnordered    : (Elem.t -> Elem.t) -> queue -> queue

  (* ---- draining ---- *)

  (* Pop while the minimum satisfies the predicate: the popped elements
     (ascending) and the rest. This is "all events due by time t". *)
  val takeWhileMin : (Elem.t -> bool) -> queue -> Elem.t list * queue
  (* The queue without its `n` smallest elements; `n <= 0` gives the queue
     back and `n >= size` gives `empty`. Same as `#2 o takeMin n`. *)
  val dropMin      : int -> queue -> queue

  (* ---- comparison ----

     Lexicographic comparison of the two ascending drains under
     `Elem.compare`. `equal (a, b)` is `compare (a, b) = EQUAL`: the queues
     hold the same multiset up to `Elem.compare`. O(n log n). *)
  val compare : queue * queue -> order
  val equal   : queue * queue -> bool

  (* ---- self-check ----

     True when the representation is well formed: heap order holds at every
     node, the stored size equals the node count, and any structure-specific
     rule (e.g. the leftist rank rule) holds. Every queue built through this
     interface satisfies it; it exists for tests. O(n). *)
  val invariant : queue -> bool
end

(* The primitives a heap must supply for `PQueueFromCore` to derive the rest
   of PQUEUE. `foldUnordered` must visit every element exactly once and must
   not depend on the program stack for deep heaps. *)
signature PQUEUE_CORE =
sig
  structure Elem : ORDERED
  type queue

  val empty     : queue
  val isEmpty   : queue -> bool
  val size      : queue -> int
  val insert    : Elem.t * queue -> queue
  val findMin   : queue -> Elem.t option
  val deleteMin : queue -> (Elem.t * queue) option
  val merge     : queue * queue -> queue
  val fromList  : Elem.t list -> queue
  val foldUnordered : (Elem.t * 'a -> 'a) -> 'a -> queue -> 'a
  val invariant : queue -> bool
end

(* A persistent priority queue of (priority, payload) pairs.

   Unlike PQUEUE the payload type is polymorphic and takes no part in the
   order, so callers need not pack tuples into a hand-written ORDERED. Entries
   with equal priorities leave in the order they were inserted (FIFO): every
   insert is stamped with a counter held as a LargeInt.int, so the counter
   cannot overflow. There is deliberately no `merge`: the counters of two
   independent queues are not comparable. *)
signature KEYED_PQUEUE =
sig
  structure Prio : ORDERED
  type 'a queue

  val empty     : 'a queue
  val isEmpty   : 'a queue -> bool
  val size      : 'a queue -> int

  val singleton  : Prio.t * 'a -> 'a queue
  val insert     : Prio.t * 'a * 'a queue -> 'a queue
  (* Insert left to right; among equal priorities earlier list elements leave
     first, and all of them leave after equal entries already in the queue. *)
  val insertList : (Prio.t * 'a) list * 'a queue -> 'a queue
  val fromList   : (Prio.t * 'a) list -> 'a queue

  (* Entry with the smallest priority (the oldest such), or NONE. *)
  val findMin    : 'a queue -> (Prio.t * 'a) option
  val deleteMin  : 'a queue -> (Prio.t * 'a * 'a queue) option
  (* Raise Empty on an empty queue. *)
  val findMin'   : 'a queue -> Prio.t * 'a
  val deleteMin' : 'a queue -> Prio.t * 'a * 'a queue

  (* Ascending priority, FIFO among equals. *)
  val toSortedList : 'a queue -> (Prio.t * 'a) list
  val foldl        : (Prio.t * 'a * 'b -> 'b) -> 'b -> 'a queue -> 'b
  val takeMin      : int -> 'a queue -> (Prio.t * 'a) list * 'a queue
  val takeWhileMin : (Prio.t * 'a -> bool) -> 'a queue
                     -> (Prio.t * 'a) list * 'a queue

  (* Every entry once, in unspecified order, O(n). *)
  val toList : 'a queue -> (Prio.t * 'a) list
  val exists : (Prio.t * 'a -> bool) -> 'a queue -> bool

  (* Transform the payloads / keep the matching entries, O(n). Priorities and
     the FIFO order among the surviving entries are preserved. The function
     is called exactly once per entry, in an unspecified order (it is NOT the
     priority order), so give it no side effects that depend on the order. *)
  val map    : ('a -> 'b) -> 'a queue -> 'b queue
  val filter : (Prio.t * 'a -> bool) -> 'a queue -> 'a queue

  (* Heap order (priority, then insertion stamp), every stamp below the
     queue's counter, stored size equals node count. For tests. O(n). *)
  val invariant : 'a queue -> bool
end

(* An integer-indexed priority queue supporting `decreaseKey`, the operation a
   pairing heap cannot offer without node handles. Each key in [0, n) has at
   most one priority; `insert` sets/overwrites it, `decreaseKey` lowers it (and
   is a no-op if the new priority is not smaller), and `deleteMin` returns the
   key with the smallest priority. Backed by a binary heap over an array plus a
   position map, this is the classic Dijkstra/Prim queue. It is EPHEMERAL
   (mutable), unlike the persistent heaps above.

   `IndexedHeap (P)` gives priorities of any ordered type (`prio = P.t`);
   `IndexedPQueue` is the instance with `prio = real`.

   Exceptions from the order: if `P.compare` raises inside `insert`,
   `decreaseKey`, `deleteMin` or `remove`, the exception propagates and the
   queue is exactly as it was before the call (every comparison is made
   before the first write). If it raises inside `fromList`, no queue is
   returned. `IndexedPQueue`'s own order never raises.

   Storage: the queue keeps its arrays (n slots each) for its whole life. The
   priority of a key that has left the queue (`deleteMin`, `remove`, `clear`)
   is no longer referenced by the queue, with one exception: the first
   priority the queue was ever given is kept until the queue itself is
   dropped. *)
signature INDEXED_PQUEUE =
sig
  type t
  type prio

  (* A queue over keys [0, n). Raises Subscript if n < 0. *)
  val make        : int -> t
  (* The n given to `make`/`fromList`. *)
  val capacity    : t -> int
  val size        : t -> int
  val isEmpty     : t -> bool
  (* True if key k currently has a priority in the queue (false for any k
     outside [0, n)). *)
  val contains    : t -> int -> bool
  (* Current priority of key k, or NONE if not present or out of range. *)
  val priority    : t -> int -> prio option

  (* Insert key k with priority p (overwrites any existing priority for k).
     Raises Subscript if k is out of [0, n). IndexedPQueue also raises Domain
     if p is NaN, which has no place in the order; the queue is then
     unchanged. When both apply (bad key and NaN) it is Subscript. *)
  val insert      : t -> int -> prio -> unit
  (* Lower key k's priority to p; no-op if k is absent or out of range, or p
     is not smaller (NaN never is). *)
  val decreaseKey : t -> int -> prio -> unit
  (* Remove and return the (key, priority) with the smallest priority, or NONE. *)
  val deleteMin   : t -> (int * prio) option
  (* Peek the smallest (key, priority) without removing, or NONE. *)
  val peekMin     : t -> (int * prio) option

  (* Remove key k wherever it sits in the heap, returning its priority; NONE
     (and no change) if k is absent or out of range. O(log n). *)
  val remove      : t -> int -> prio option
  (* Remove every key. O(size); the arrays are kept, so the queue can be
     refilled at the usual cost per insert. *)
  val clear       : t -> unit
  (* The (key, priority) pairs currently present, in unspecified order. *)
  val toList      : t -> (int * prio) list
  (* `fromList n kps` is a queue over [0, n) holding the pairs; a key listed
     twice keeps its last priority, as with successive inserts. Built by
     bottom-up heapify in O(n + length kps). Raises Subscript if n < 0 or a
     key is out of range (and IndexedPQueue raises Domain on a NaN). For
     IndexedPQueue a negative n is reported first; after that the pairs are
     checked in list order and the first bad pair decides the exception, so
     a NaN listed before an out-of-range key gives Domain. *)
  val fromList    : int -> (int * prio) list -> t

  (* Heap order, and position map consistent with the heap array. For tests. *)
  val invariant   : t -> bool
end
