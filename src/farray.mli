(* Pierre Karpman 2026-02 *)

type 'a farray
val length : 'a farray -> int
val init : int -> (int -> 'a) -> 'a farray
val get : 'a farray -> int -> 'a
val set : 'a farray -> int -> 'a -> 'a farray
val pop : 'a farray -> 'a farray
val push : 'a -> 'a farray -> 'a farray
val map : ('a -> 'b) -> 'a farray -> 'b farray
val mapi : (int -> 'a -> 'b) -> 'a farray -> 'b farray
val for_all : ('a -> bool) -> 'a farray -> bool
val for_alli : (int -> 'a -> bool) -> 'a farray -> bool
val exists : ('a -> bool) -> 'a farray -> bool
val existsi : (int -> 'a -> bool) -> 'a farray -> bool
val fold_right : ('a -> 'b -> 'b) -> 'a farray -> 'b -> 'b
val fold_left : ('a -> 'b -> 'a) -> 'b farray -> 'a -> 'a
val find_opt : ('a -> bool) -> 'a farray -> 'a option
val find_map : ('a -> 'b option) -> 'a farray -> 'b option
val find_index : ('a -> bool) -> 'a farray -> int option
val find_mapi : (int -> 'a -> 'b option) -> 'a farray -> 'b option
val to_list : 'a farray -> 'a list
val to_list_rev : 'a farray -> 'a list
val of_list : 'a list -> 'a farray
val append : 'a farray -> 'a farray -> 'a farray
val concat : 'a farray list -> 'a farray
