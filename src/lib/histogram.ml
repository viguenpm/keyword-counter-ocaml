(*
  FPSE Assignment 4

  Name                  : Vigen Pogosyan
  List of Collaborators :

  See `histogram.mli` for the requirements. Your answers go in this file.

  To get this project to build, you should first fill in some dummy headers for each function
  declared by the .mli file, like we do for you with `increment`. Once you have something for
  each declared value, and they have the correct types, then the project should build, and you
  can begin implementing the correct behavior.
*)

open Core

(* This is to silence the warning for unused variables until everything here is implemented. *)
[@@@ocaml.warning "-27"]

(*
  Here we use a functor. `Keyword_map` is a module for mapping keywords to values. You will make a functor
  in the next assignment. Here, you can just take for granted that this works.

  Check the module signatures for both `Map` and `Keyword_map`. Some useful functions will be inside
  `Keyword_map`, and some will be inside `Map`.
*)

module Keyword_map = Core.Map.Make(Keyword)

type t = int Keyword_map.t [@@deriving compare]

let empty : t = Keyword_map.empty

let increment (hist : t) (key : Keyword.t) : t =
  Map.update hist key ~f:(function
    | None -> 1
    | Some c -> c + 1
  )

let increment_many (hist : t) (keys : Keyword.t list) : t =
  List.fold keys ~init:hist ~f:increment

let to_ordered_alist (hist : t) : (Keyword.t * int) list =
  hist
  |> Map.to_alist
  |> List.sort ~compare:(fun (k1, c1) (k2, c2) ->
         match Int.descending c1 c2 with
         | 0 -> Keyword.compare k1 k2
         | x -> x)

let of_alist (ls : (Keyword.t * int) list) : t =
  List.fold ls ~init:empty ~f:(fun acc (k, v) ->
      if v < 0 then invalid_arg "of_alist: negative count";
      if v = 0 then acc
      else
        let rec add_n h n = 
          if n = 0 then h 
          else add_n (increment h k) (n - 1) in
        add_n acc v)

let t_of_sexp (sx : Sexp.t) : t =
  sx
  |> List.t_of_sexp (Tuple2.t_of_sexp Keyword.t_of_sexp Int.t_of_sexp)
  |> of_alist

(* ... fill in the rest of the module below to satisfy the mli, except sexp_of_t ... *)

(*
  We implement this for you to help you avoid simple autograder failures. However, the inverse,
  `t_of_sexp` is still up to you.

  This relies on your implementation of `to_ordered_alist`.

  If we did not care about ordering in the string representation, we would use `Keyword_map.sexp_of_t`.
  However, the autograder will compare strings and needs an ordered serialized histogram.
*)
let sexp_of_t (hist : t) : Sexp.t =
  hist 
  |> to_ordered_alist
  |> List.sexp_of_t (Tuple2.sexp_of_t Keyword.sexp_of_t Int.sexp_of_t)

let to_string (t : t) : string =
  Sexp.to_string (sexp_of_t t)
