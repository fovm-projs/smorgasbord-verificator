type ast_node =
  | Atom of string
  | List of ast_node list

type token =
  | Identificator of string
  | String of string
  | OpenParen
  | CloseParen

let explode text = List.init (String.length text) (String.get text)

let tokenize text =
  let chars = explode text in
  let rec aux acc current_word = function
    | [] ->
        let final = if current_word = "" then acc else Identificator current_word :: acc in
        List.rev final
    | '(' :: rest ->
        let acc = if current_word = "" then acc else Identificator current_word :: acc in
        aux (OpenParen :: acc) "" rest
    | ')' :: rest ->
        let acc = if current_word = "" then acc else Identificator current_word :: acc in
        aux (CloseParen :: acc) "" rest
    | ' ' :: rest ->
        let acc = if current_word = "" then acc else Identificator current_word :: acc in
        aux acc "" rest
    | char :: rest ->
        aux acc (current_word ^ String.make 1 char) rest
  in
  aux [] "" chars

let rec string_of_ast = function
  | Atom str -> str
  | List nodes ->
      let contents = List.map string_of_ast nodes in
      "(" ^ (String.concat " " contents) ^ ")"

let string_of_token = function
  | OpenParen -> "("
  | CloseParen -> ")"
  | Identificator s -> "ID:" ^ s
  | String s -> "STRING:" ^ s

