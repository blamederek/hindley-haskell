(* No type annotations anywhere: every signature below is inferred. *)

type 'a tree =
  | Leaf
  | Node of 'a tree * 'a * 'a tree

let rec insert x = function
  | Leaf -> Node (Leaf, x, Leaf)
  | Node (l, y, r) ->
      if x < y then Node (insert x l, y, r)
      else if x > y then Node (l, y, insert x r)
      else Node (l, y, r)

let rec to_list = function
  | Leaf -> []
  | Node (l, x, r) -> to_list l @ (x :: to_list r)

let tree_sort xs = to_list (fold_left (fun t x -> insert x t) Leaf xs)

(* let-polymorphism: [id] is used at two different types *)
let pair = let id x = x in (id 1, id "one")

let rec is_even n = if n = 0 then true else is_odd (n - 1)
and is_odd n = if n = 0 then false else is_even (n - 1)

let () = print (show (tree_sort [5; 2; 8; 1; 9; 3]))
let () = print (show (tree_sort ["pear"; "apple"; "fig"]))
let () = print (show (filter is_even (range 1 10)))
