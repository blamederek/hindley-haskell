-- | The standard library, written in the object language itself.
module Stdlib (stdlib) where

stdlib :: String
stdlib = unlines
  [ "type 'a option = None | Some of 'a"
  , "let not b = if b then false else true"
  , "let fst (a, _) = a"
  , "let snd (_, b) = b"
  , "let compose f g x = f (g x)"
  , "let rec fold_left f acc = function"
  , "  | [] -> acc"
  , "  | x :: xs -> fold_left f (f acc x) xs"
  , "let reverse xs = fold_left (fun acc x -> x :: acc) [] xs"
  , "let fold_right f xs init = fold_left (fun acc x -> f x acc) init (reverse xs)"
  , "let map f xs = fold_right (fun x acc -> f x :: acc) xs []"
  , "let filter p xs = fold_right (fun x acc -> if p x then x :: acc else acc) xs []"
  , "let append xs ys = fold_right (fun x acc -> x :: acc) xs ys"
  , "let length xs = fold_left (fun n _ -> n + 1) 0 xs"
  , "let sum xs = fold_left (+) 0 xs"
  , "let rec range lo hi = if lo > hi then [] else lo :: range (lo + 1) hi"
  , "let concat_map f xs = fold_right (fun x acc -> append (f x) acc) xs []"
  , "let rec iter f = function"
  , "  | [] -> ()"
  , "  | x :: xs -> let () = f x in iter f xs"
  ]
