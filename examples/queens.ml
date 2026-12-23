let rec safe col dist = function
  | [] -> true
  | q :: qs ->
      q <> col && q <> col + dist && q <> col - dist && safe col (dist + 1) qs

let queens n =
  let rec place row =
    if row = 0 then [[]]
    else
      place (row - 1)
      |> concat_map (fun board ->
           range 1 n
           |> filter (fun col -> safe col 1 board)
           |> map (fun col -> col :: board))
  in place n

let () = print ("solutions for 6 queens: " ^ show (length (queens 6)))
let () = iter (fun board -> print (show board)) (queens 6)
