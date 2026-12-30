(* pqueue.sig

   A purely functional priority queue (min-heap) parameterised over an element
   ordering, implemented as a pairing heap.

   The queue is a min-queue: `findMin`/`deleteMin` return the element that is
   smallest under `Elem.compare`. A max-queue (or any other priority order) is
   obtained simply by instantiating the functor with a different ordering --
   see the README. Duplicate elements (equal under `compare`) are kept; the
   queue is a multiset.

   All operations are persistent: updates return a new queue and leave the
   argument unchanged. *)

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
end

(* An integer-indexed priority queue supporting `decreaseKey`, the operation a
   pairing heap cannot offer without node handles. Each key in [0, n) has at
   most one priority; `insert` sets/overwrites it, `decreaseKey` lowers it (and
   is a no-op if the new priority is not smaller), and `deleteMin` returns the
   key with the smallest priority. Backed by a binary heap over an array plus a
   position map, this is the classic Dijkstra/Prim queue. It is EPHEMERAL
   (mutable), unlike the persistent pairing heap above. Priorities are reals. *)
signature INDEXED_PQUEUE =
sig
  type t

  (* A queue over keys [0, n). *)
  val make        : int -> t
  val size        : t -> int
  val isEmpty     : t -> bool
  (* True if key k currently has a priority in the queue. *)
  val contains    : t -> int -> bool
  (* Current priority of key k, or NONE if not present. *)
  val priority    : t -> int -> real option

  (* Insert key k with priority p (overwrites any existing priority for k).
     Raises Subscript if k is out of [0, n), and Domain if p is NaN, which has
     no place in the order; the queue is then unchanged. *)
  val insert      : t -> int -> real -> unit
  (* Lower key k's priority to p; no-op if k absent or p is not smaller (NaN
     never is). *)
  val decreaseKey : t -> int -> real -> unit
  (* Remove and return the (key, priority) with the smallest priority, or NONE. *)
  val deleteMin   : t -> (int * real) option
  (* Peek the smallest (key, priority) without removing, or NONE. *)
  val peekMin     : t -> (int * real) option
end
