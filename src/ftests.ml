(* Pierre Karpman 2026-02

some simple tests, not nearly as thorough as they should be...
*)

open Farray

let fa = init 27 Fun.id

let fa1 = init 10 Fun.id

let fa2 = init 17 (fun x -> x + 10)

let test_get () =
    get fa 12 = 12 &&
    get fa 26 = 26

let test_set () =
    let fa' = set fa 26 27 in
    get fa 26 = 26 &&
    get fa' 26 = 27

let test_map () =
    let fa' = map (fun x -> x / 2) fa in
    get fa' 26 = 13 &&
    get fa' 25 = 12 &&
    get fa' 24 = 12

let test_mapi () =
    let fa' = mapi (fun i x -> x * i) fa in
    get fa' 13 = 169 &&
    get fa' 12 = 144

let test_to_list () =
    to_list fa = (List.init 27 Fun.id)

let test_to_list_rev () =
    to_list_rev fa = List.rev @@ List.init 27 Fun.id

let test_of_list () =
    of_list (List.init 27 Fun.id) = fa &&
    of_list (List.init 10 Fun.id) = fa1 &&
    of_list (List.init 17 (fun x -> x + 10)) = fa2 &&
    of_list [] = (init 0 (fun _ -> ())) &&
    of_list (List.init 89 Fun.id) = (init 89 Fun.id)

let test_append () =
    fa = (append fa1 fa2)

let test_concat () =
    fa = concat [fa1; fa2] &&
    let a1 = of_list [0;1;2;3] in
    let a2 = of_list [4;5;6;7] in
    let a3 = of_list [8;9;10] in
    to_list @@ concat [a1; a2; a3] = [0; 1; 2; 3; 4; 5; 6; 7; 8; 9; 10]

let test_find_opt () =
    find_opt (fun x -> x > 30) fa = None &&
    find_opt (fun x -> x > 20) fa = Some 21

let test_find_index () =
    find_index (fun x -> x > 30) fa = None &&
    find_index (fun x -> x > 20) fa = Some 21 &&
    find_index (fun x -> (x + 1) mod 7 = 0) fa = Some 6

let test_find_map () =
    let f b x =
        if x * x > b then Some x else None
    in
    find_map (f 20000) fa = None &&
    find_map (f 20) fa = Some 5

let test_find_mapi () =
    let f b i x =
        if x + i > b then Some x else None
    in
    find_mapi (f 20000) fa = None &&
    find_mapi (f 20) fa = Some 11

let test_pop () =
    let fa' = pop fa1 in
    let fa'' = pop fa' in
    to_list fa' = List.init 9 Fun.id &&
    to_list fa'' = List.init 8 Fun.id &&
    fa'' = init 8 Fun.id &&
    pop (init 1 Fun.id) = (init 0 Fun.id) &&
    init 5 Fun.id = pop @@ pop @@ pop @@ pop @@ pop fa1

let test_push () =
    push 0 (init 0 Fun.id) = (init 1 Fun.id) &&
    init 11 Fun.id = push 10 fa1 &&
    init 12 Fun.id = push 11 @@ push 10 fa1 &&
    init 13 Fun.id = push 12 @@ push 11 @@ push 10 fa1 &&
    init 28 Fun.id = push 27 fa

let test_push_pop () =
    pop @@ push 0 fa = fa &&
    pop @@ pop @@ push 1 @@ push 0 fa = fa

let test_fold_left () =
    fold_left (+) fa 0 = List.fold_right (+) (List.init 27 Fun.id) 0 &&
    fold_left ( * ) fa2 1 = List.fold_right ( * ) (List.init 17 (fun x -> x + 10)) 1

let test_fold_right () =
    let tol2 a = fold_right List.cons a [] in
    tol2 @@ init 27 Fun.id = List.init 27 Fun.id

let test_for_all () =
    for_all (fun _ -> false) (init 0 Fun.id) &&
    for_all (fun x -> x < 30) fa &&
    not (for_all (fun x -> x < 20) fa)

let test_for_alli () =
    for_alli (fun _ _ -> false) (init 0 Fun.id) &&
    for_alli (fun i x -> x = i) fa &&
    for_alli (fun i x -> x > i) (init 10 (fun x -> x + 1)) &&
    not (for_alli (fun i x -> x > i) fa)

let test_exists () =
    not (exists (fun _ -> true) (init 0 Fun.id)) &&
    exists (fun x -> x > 20) fa &&
    not (exists (fun x -> x > 26) fa)

let test_existsi () =
    not (existsi (fun _ _ -> true) (init 0 Fun.id)) &&
    existsi (fun i x -> x = i) fa &&
    not (existsi (fun i x -> x <> i) fa)

let test_all () =
    assert (test_get ()) ;
    assert (test_set ()) ;
    assert (test_map ()) ;
    assert (test_mapi ()) ;
    assert (test_to_list ()) ;
    assert (test_to_list_rev ()) ;
    assert (test_of_list ()) ;
    assert (test_append ()) ;
    assert (test_concat ()) ;
    assert (test_find_opt ()) ;
    assert (test_find_index ()) ;
    assert (test_find_map ()) ;
    assert (test_find_mapi ()) ;
    assert (test_pop ()) ;
    assert (test_push ()) ;
    assert (test_push_pop ()) ;
    assert (test_fold_left ()) ;
    assert (test_fold_right ()) ;
    assert (test_for_all ()) ;
    assert (test_for_alli ()) ;
    assert (test_exists ()) ;
    assert (test_existsi ()) ;
    true

;;

if test_all () then print_string "farray tests: all tests successful\n"
