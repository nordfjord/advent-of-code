open Base

module type Ordered = sig
  type t

  val compare : t -> t -> int
end

exception Empty

type 'a t

val create : (module Ordered with type t = 'a) -> ?size:int -> unit -> 'a t
val copy : 'a t -> 'a t
val length : 'a t -> int
val is_empty : 'a t -> bool
val add : 'a t -> 'a -> unit

(** Returns the minimum element. Raises [Empty] if the heap is empty. *)
val minimum : 'a t -> 'a

(** Removes the minimum element. Raises [Empty] if the heap is empty. *)
val remove : 'a t -> unit

(** Replaces the minimum element, or adds to an empty heap. *)
val remove_and_add : 'a t -> 'a -> unit

(** Removes and returns the minimum element. Raises [Empty] if the heap is empty. *)
val pop_minimum : 'a t -> 'a

(** Iteration and folding present elements in arbitrary order. *)
val iter : ('a -> unit) -> 'a t -> unit

val fold : ('a -> 'acc -> 'acc) -> 'a t -> 'acc -> 'acc

(** Drains the heap as elements are produced by the sequence. *)
val to_sequence_mutable : 'a t -> 'a Sequence.t

(** Produces a sorted sequence without mutating the heap. *)
val to_sequence : 'a t -> 'a Sequence.t
