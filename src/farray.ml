(* Pierre Karpman 2026-02 *)

type 'a tree = E | N of 'a * 'a tree * 'a tree
type 'a farray = { length : int ; a : 'a tree }

(* general helpers *)

(* log2 i is the depth of the node of index i, starting from root with index 1 and depth 0
   currently pretty naive, but it's never used in critical places
   ideally would be implemented usin a fast lzc/nlz function *)
let rec _log2 i =
    if i = 1 then 0 else 1 + (_log2 (i/2))

let _read_bit i n = (i lsr n) land 1

(* useful for ordered traversals, implemented as bfs
   an imperative implementation could be used here since
   it's really only used internally in an ephemeral fashion,
   but the classical purely functional implementation also works... *)
type 'a _queue = { out : 'a list; inp : 'a list }

let _push x { out = y ; inp = z } = { out = y ; inp = x::z }

let rec _pop_opt
    = function
    | { out = [] ; inp = [] } -> None
    | { out = y::ys ; inp = z } -> Some (y, { out = ys ; inp = z })
    | { out = [] ; inp = z } -> (_pop_opt[@tailcall]) { out = List.rev z ; inp = [] }

(*****)

let length { length } = length

(* internally, indexing more logically starts at one rather
   than zero, like implemented by these three functions
   the two last help to bootstrap zero-based indexing,
   which is the only one publicly exposed
*)
let _init1 n f =
    let[@tail_mod_cons] rec _init i =
        if i > n then E else
        N (f i, (_init[@tailcall]) (2 * i), _init (2 * i + 1))
    in
    { length = n ; a = _init 1 }

let _get1 { length ; a } i =
    let rec _get d (* d is the depth of the index in the current tree *)
        = function
        | E -> assert false
        | N (x, k1, k2) -> if d = 0 then x else
                           if _read_bit i (d - 1) = 0 then
                           (_get[@tailcall]) (d - 1) k1 else
                           (_get[@tailcall]) (d - 1) k2
    in
    if i <= 0 || i > length then raise (Invalid_argument "index out of bounds") else
    _get (_log2 i) a

let _set1 { length ; a } i v =
    let[@tail_mod_cons] rec _set d
        = function
        | E -> assert false
        | N (x, k1, k2) -> if d = 0 then N (v, k1, k2) else
                           if _read_bit i (d - 1) = 0 then
                           N (x, (_set[@tailcall]) (d - 1) k1, k2) else
                           N (x, k1, (_set[@taillcall]) (d - 1) k2)
    in
    if i <= 0 || i > length then raise (Invalid_argument "index out of bounds") else
    { length ; a = _set (_log2 i) a }

(* initialisation and access *)
let init n f =
    let[@tail_mod_cons] rec _init i =
        if i > n then E else
        N (f (i - 1), (_init[@tailcall]) (2 * i), _init (2 * i + 1))
    in
    { length = n ; a = _init 1 }

let get a i = _get1 a (i + 1)

let set a i v = _set1 a (i + 1) v

(* dynamic stuff *)

let pop {length ; a } =
    let pi = length / 2 in (* parent id in base-1 indexing *)
    let[@tail_mod_cons] rec _pop a d
        = match a with
        | E -> raise (Invalid_argument "index out of bounds")
        | N (x, k1, k2) -> if d = 0 then
                               (if k2 = E then N (x, E, E) else N (x, k1, E))
                           else if _read_bit pi (d - 1) = 0 then
                           N (x, (_pop[@taillcall]) k1 (d - 1), k2) else
                           N (x, k1, (_pop[@taillcall]) k2 (d - 1))
    in
    if length = 1 then {length = 0 ; a = E } else
    { length = length - 1; a = _pop a (_log2 pi) }

let push v {length ; a } =
    let pi = (length + 1) / 2 in
    let n = N (v, E, E) in
    let[@tail_mod_cons] rec _push a d
        = match a with
        | E -> assert false
        | N (x, k1, k2) -> if d = 0 then
                               (if k1 = E then N (x, n, E) else N (x, k1, n))
                           else if _read_bit pi (d - 1) = 0 then
                           N (x, (_push[@taillcall]) k1 (d - 1), k2) else
                           N (x, k1, (_push[@taillcall]) k2 (d - 1))
    in
    if length = 0 then { length = 1 ; a = n } else
    { length = length + 1; a = _push a (_log2 pi) }

(* str84ward traversals *)
(* no guarantee on the evaluation order,
   but doesn't matter since it's supposed to be puuuuuure *)

let map f { length ; a } =
    let[@tail_mod_cons] rec _map
        = function
        | E -> E
        | N (x, k1, k2) -> N (f x, (_map[@tailcall]) k1, _map k2)
    in
    { length ; a = _map a }

let for_all f { a } =
    let rec _for_all
        = function
        | E -> true
        | N (x, k1, k2) -> f x && _for_all k1 && _for_all k2
    in
    _for_all a

let exists f { a } =
    let rec _exists
        = function
        | E -> false
        | N (x, k1, k2) -> f x || _exists k1 || _exists k2
    in
    _exists a

let mapi f { length ; a } =
    let[@tail_mod_cons] rec _mapi a i
        = match a with
        | E -> E
        | N (x, k1, k2)
            -> N (f (i - 1) x, (_mapi[@tailcall]) k1 (2 * i), _mapi k2 (2 * i + 1))
    in
    { length ; a = _mapi a 1 }

let for_alli f { a } =
    let rec _for_alli i
        = function
        | E -> true
        | N (x, k1, k2) -> f (i - 1) x
                           && _for_alli (2 * i) k1 && _for_alli (2 * i + 1) k2
    in
    _for_alli 1 a

let existsi f { a } =
    let rec _existsi i
        = function
        | E -> false
        | N (x, k1, k2) -> f (i - 1) x
                           || _existsi (2 * i) k1 || _existsi (2 * i + 1) k2
    in
    _existsi 1 a

(* folds *)

let fold_right f { a } e =
    let ($$) = f in
    let rec loop q =
        match _pop_opt q with
        | None -> e
        | Some (N (x, E, E), qs) -> x $$ loop qs
        | Some (N (x, k, E), qs) -> x $$ loop @@ _push k qs
        | Some (N (x, k1, k2), qs) -> x $$ loop @@ _push k2 @@ _push k1 qs
        | _ -> assert false
    in
    if a = E then e else
    loop { out = [] ; inp = [a] }

let fold_left f { a } e =
    let rec loop acc q =
        match _pop_opt q with
        | None -> acc
        | Some (N (x, E, E), qs) -> (loop[@tailcall]) (f acc x) qs
        | Some (N (x, k, E), qs) -> (loop[@tailcall]) (f acc x) (_push k qs)
        | Some (N (x, k1, k2), qs) -> (loop[@tailcall]) (f acc x) (_push k2 @@ _push k1 qs)
        | _ -> assert false
    in
    if a = E then e else
    loop e { out = [] ; inp = [a] }

(* lazy variants... code duplication for less code duplication later
   not really convinced it's a good idea tho, so kept internal *)
let fold_right_lazy f { a } e =
    let ($$) = f in
    let rec loop q =
        match _pop_opt q with
        | None -> e
        | Some (N (x, E, E), qs) -> x $$ lazy (loop qs)
        | Some (N (x, k, E), qs) -> x $$ lazy (loop @@ _push k qs)
        | Some (N (x, k1, k2), qs) -> x $$ lazy (loop @@ _push k2 @@ _push k1 qs)
        | _ -> assert false
    in
    if a = E then e else
    loop { out = [] ; inp = [a] }

let fold_righti_lazy f { a } e =
    let rec loop i q =
        match _pop_opt q with
        | None -> e
        | Some (N (x, E, E), qs) -> f i x (lazy (loop (i + 1) qs))
        | Some (N (x, k, E), qs) -> f i x (lazy (loop (i + 1) @@ _push k qs))
        | Some (N (x, k1, k2), qs) -> f i x (lazy (loop (i + 1) @@ _push k2 @@ _push k1 qs))
        | Some (E, _) -> assert false
    in
    if a = E then e else
    loop 0 { out = [] ; inp = [a] }

(* some order-dependent scannign *)

let find_opt f a =
    let fo x y = if f x then Some x else Lazy.force y in
    fold_right_lazy fo a None

let find_map f a =
    let fm x y =
        let r = f x in
        if r = None then Lazy.force y else r
    in
    fold_right_lazy fm a None

let find_index f a =
    let fi i x y = if f x then Some i else Lazy.force y in
    fold_righti_lazy fi a None

let find_mapi f a =
    let fmi i x y =
        let r = f i x in
        if r = None then Lazy.force y else r
    in
    fold_righti_lazy fmi a None

(* conversion & append *)

(* sadly duplicated from fold_right, so as to
   exploit the tail modulo cons possibility *)
let _to_list_append { a } acc =
    let[@tail_mod_cons] rec loop q =
        match _pop_opt q with
        | None -> acc
        | Some (N (x, E, E), qs) -> x::((loop[@tailcall]) qs)
        | Some (N (x, k, E), qs) -> x::((loop[@tailcall]) @@ _push k qs)
        | Some (N (x, k1, k2), qs) -> x::((loop[@tailcall]) @@ _push k2 @@ _push k1 qs)
        | _ -> assert false
    in
    if a = E then acc else
    loop { out = [] ; inp = [a] }

let to_list a = _to_list_append a []

(* appends a in reverse order to acc *)
let _to_list_rev_append a acc = fold_left (Fun.flip List.cons) a acc

let to_list_rev a = _to_list_rev_append a []

(* linear-time of_list: build the tree from the bottom
   (the usual algorithm for this kinda stuff) *)

(* some helpers specific to of_list... keep 'em close *)
(* how many nodes at each depth? *)
let _depth_card x =
    if x = 0 then raise (Invalid_argument "_depth_card") else
    let h = _log2 x in
    let dh = x - (1 lsl h) + 1 in
    dh, (List.init h (fun i -> 1 lsl (h - 1 - i)))

(* reverse two-by-two, and
   add some E filler in the front *)
let _revnfill x flen =
    let rec rnf flen acc
        = function
        | [] -> if flen = 0 then acc else (rnf[@tailcall]) (flen - 1) (E::acc) []
        | x::[] -> (rnf[@tailcall]) (flen - 1) (x::E::acc) []
        | x1::x2::xs -> (rnf[@tailcall]) flen (x1::x2::acc) xs
    in
    rnf flen [] x

(* do both in one pass *)
let _revlen x =
    let rec rl len acc
        = function
        | [] -> len, acc
        | x::xs -> (rl[@tailcall]) (len + 1) (x::acc) xs
    in
    rl 0 [] x

(* main version has input already reverses and length
   known, for more economical joint use with
   to_list_rev in append *)
(* argument for linear cost of loop:
   every element of ins1 is popped once to out,
   then popped once from out to ins2';
   every element of ins2 is popped once
   that's it
*)
let _of_list_rev xr length  =
    if length = 0 then { length ; a = E } else
    let dc, dcs = _depth_card length in
    let rec starter = E::starter in
    let rec loop ins1 ins2 outs outlen dc dcs =
        if dc = 0 then
            match dcs with
            | [] -> outs
            | x::xs -> let filler_len = 2 * x - outlen in
                       let ins2' = _revnfill outs filler_len in
                       (loop[@tailcall]) ins1 ins2' [] 0 x xs
        else match ins1, ins2 with
        | x::xs, y1::y2::ys -> loop xs ys ((N (x, y1, y2))::outs) (outlen + 1) (dc - 1) dcs
        | _ -> assert false
    in
    { length ; a = List.hd @@ loop xr starter [] 0 dc dcs }

let of_list x =
    let length, xr = _revlen x in _of_list_rev xr length

(* linear-time *)
let append ({ length = len1} as a1) ({ length = len2} as a2) =
    _of_list_rev (_to_list_rev_append a2 @@ to_list_rev a1) (len1 + len2)

(* builds the big list, but otherwise not inefficient? *)
let concat ax =
    let fox c { length } =  c + length in
    let foy = _to_list_rev_append in
    let foxey (x, y) e = fox x e, foy e y in
    let tot_len, as_list = List.fold_left foxey (0, []) ax in
    _of_list_rev as_list tot_len
