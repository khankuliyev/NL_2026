type token = Num of float | Op of char | End
type expr = Number of float | Unary of int * expr | Binary of char * int * expr * expr
exception Error of int * string

let tokenize s =
  let n = String.length s in
  let rec scan i acc =
    if i = n then List.rev ((End, i) :: acc) else
    match s.[i] with
    | ' ' | '\t' -> scan (i + 1) acc
    | '0'..'9' | '.' ->
        let j = ref i in
        while !j < n && (match s.[!j] with '0'..'9' | '.' -> true | _ -> false)
        do incr j done;
        let text = String.sub s i (!j - i) in
        (match float_of_string_opt text with
         | Some x -> scan !j ((Num x, i) :: acc)
         | None -> raise (Error (i, "неверное число")))
    | ('+' | '-' | '*' | '/' | '^' | '(' | ')') as c ->
        scan (i + 1) ((Op c, i) :: acc)
    | _ -> raise (Error (i, "неизвестный символ"))
  in Array.of_list (scan 0 [])

let parse tokens =
  let i = ref 0 in
  let peek () = tokens.(!i) in
  let take () = let t = peek () in incr i; t in
  let rec expression () =
    let rec more left = match peek () with
      | (Op ('+' | '-' as op), pos) ->
          ignore (take ()); more (Binary (op, pos, left, term ()))
      | _ -> left
    in more (term ())
  and term () =
    let rec more left = match peek () with
      | (Op ('*' | '/' as op), pos) ->
          ignore (take ()); more (Binary (op, pos, left, unary ()))
      | _ -> left
    in more (unary ())
  and unary () = match peek () with
    | (Op '-', pos) -> ignore (take ()); Unary (pos, unary ())
    | (Op '+', _) -> ignore (take ()); unary ()
    | _ -> power ()
  and power () =
    let left = primary () in
    match peek () with
    | (Op '^', pos) -> ignore (take ()); Binary ('^', pos, left, unary ())
    | _ -> left
  and primary () = match take () with
    | (Num x, _) -> Number x
    | (Op '(', _) ->
        let e = expression () in
        (match take () with
         | (Op ')', _) -> e
         | (_, pos) -> raise (Error (pos, "ожидалась закрывающая скобка")))
    | (_, pos) -> raise (Error (pos, "ожидалось число или скобка"))
  in
  let result = expression () in
  match peek () with
  | (End, _) -> result
  | (_, pos) -> raise (Error (pos, "лишний символ"))

let rec eval = function
  | Number x -> x
  | Unary (_, e) -> -. eval e
  | Binary (op, pos, a, b) ->
      let x = eval a and y = eval b in
      match op with
      | '+' -> x +. y | '-' -> x -. y | '*' -> x *. y
      | '/' -> if y = 0. then raise (Error (pos, "деление на ноль")) else x /. y
      | '^' -> x ** y
      | _ -> assert false

let () =
  print_endline "Введите выражение (пустая строка — выход):";
  try while true do
    let line = read_line () in
    if String.trim line = "" then raise End_of_file;
    try Printf.printf "= %.12g\n%!" (eval (parse (tokenize line)))
    with Error (pos, message) ->
      Printf.printf "Ошибка в позиции %d: %s\n%!" (pos + 1) message
  done with End_of_file -> ()
