let ( let* ) = Result.bind

let with_error_context prefix res =
  Result.map_error (fun e -> Printf.sprintf "%s: %s" prefix e) res

let list_map f lst =
  let rec aux acc = function
    | [] -> Ok (List.rev acc)
    | x :: xs ->
        let* y = f x in
        aux (y :: acc) xs
  in
  aux [] lst
