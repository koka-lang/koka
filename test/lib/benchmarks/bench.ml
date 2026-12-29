(* Stdlib Set (AVL trees, split/join set operations). *)
let hash i = (i * 7919) mod 10000019
module Bench (K : sig type t val compare : t -> t -> int val name : string val mk : int -> t val num : t -> int end) = struct
  module S = Set.Make (K)
  let build lo n = let s = ref S.empty in for i = lo to lo + n - 1 do s := S.add (K.mk i) !s done; !s
  let run consume =
    let ic = open_in "cases.txt" in
    (try while true do
      let line = input_line ic in
      if line <> "" then Scanf.sscanf line "%s %d %d %d" (fun op n1 n2 s2 ->
        let reps = max 3 (2000000 / (n1 + n2)) in
        if consume then begin
          (* Fresh inputs for every repetition; the sets are persistent, so they only become garbage inside the timed loop. *)
          if op = "union" || op = "inter" || op = "diff" then begin
            let ins = Array.init reps (fun _ -> (build 1 n1, build s2 n2)) in
            let acc = ref 0 in
            let t0 = Unix.gettimeofday () in
            for r = 0 to reps - 1 do
              let (a, b) = ins.(r) in
              ins.(r) <- (S.empty, S.empty);
              let o = match op with "union" -> S.union a b | "inter" -> S.inter a b | _ -> S.diff a b in
              acc := !acc + (if S.is_empty o then 0 else 1)
            done;
            let ns = (Unix.gettimeofday () -. t0) *. 1e9 /. float reps in
            Printf.printf "ocaml %s c-%s %d %d %.0f (%d)\n%!" K.name op n1 n2 ns !acc
          end
        end else
        let t1 = build 1 n1 and t2 = build s2 n2 in
        let acc = ref 0 in
        let t0 = Unix.gettimeofday () in
        for _ = 1 to reps do
          let t1 = Sys.opaque_identity t1 and t2 = Sys.opaque_identity t2 in
          acc := !acc + (match op with
            | "remove" -> let s = ref t1 in for i = 1 to n1 do s := S.remove (K.mk (i * 3 mod n1 + 1)) !s done; if S.is_empty !s then 0 else 1
            | "fold" -> (S.fold (fun x s -> s + K.num x) t1 0) land 1
            | "build" -> if S.is_empty (build 1 n1) then 0 else 1
            | "lookup" -> let c = ref 0 in for i = 1 to n1 do if S.mem (K.mk (i * 3)) t1 then incr c done; !c
            | "union" -> if S.is_empty (S.union t1 t2) then 0 else 1
            | "inter" -> if S.is_empty (S.inter t1 t2) then 0 else 1
            | "diff" -> if S.is_empty (S.diff t1 t2) then 0 else 1
            | _ -> if S.subset t1 t2 then 1 else 0)
        done;
        let ns = (Unix.gettimeofday () -. t0) *. 1e9 /. float reps in
        Printf.printf "ocaml %s %s %d %d %.0f (%d)\n%!" K.name op n1 n2 ns !acc)
    done with End_of_file -> ())
end
module IntB = Bench (struct type t = int let compare = Int.compare let name = "int" let mk = hash let num x = x end)
module StrB = Bench (struct type t = string let compare = String.compare let name = "str" let mk i = "key" ^ string_of_int (hash i) let num s = let n = ref 0 in for i = 0 to String.length s - 1 do if Char.code (String.unsafe_get s i) land 0xC0 <> 0x80 then incr n done; !n end)
module PairB = Bench (struct type t = int * int let compare (a, b) (c, d) = let x = Int.compare a c in if x <> 0 then x else Int.compare b d let name = "pair" let mk i = let h = hash i in (h mod 1000, h / 1000) let num = fst end)
let () = let consume = Array.length Sys.argv > 2 && Sys.argv.(2) = "consume" in match Sys.argv.(1) with "int" -> IntB.run consume | "str" -> StrB.run consume | _ -> PairB.run consume
