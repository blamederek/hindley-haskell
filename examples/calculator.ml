(* An interpreter written inside the interpreter. *)

type expr =
  | Num of int
  | Var of string
  | Add of expr * expr
  | Mul of expr * expr
  | Let of string * expr * expr

let rec lookup name = function
  | [] -> None
  | (k, v) :: rest -> if k = name then Some v else lookup name rest

let rec eval env = function
  | Num n -> n
  | Var x ->
      (match lookup x env with
       | Some v -> v
       | None -> failwith ("unbound " ^ x))
  | Add (a, b) -> eval env a + eval env b
  | Mul (a, b) -> eval env a * eval env b
  | Let (x, bound, body) -> eval ((x, eval env bound) :: env) body

(* let x = 6 in x * (x + 1) *)
let program = Let ("x", Num 6, Mul (Var "x", Add (Var "x", Num 1)))

let () = print (show (eval [] program))
