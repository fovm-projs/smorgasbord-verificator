open Smorgasbord_verificator

let some_ast = Parser.List[
  Parser.Atom "hey"
];;

let () = 
  print_endline (Parser.string_of_ast some_ast);
;;

let run_test input =
  let tokens = Parser.tokenize input in
  Printf.printf "Input: %s\n" input;
  Printf.printf "Output: [%s]\n\n" 
    (String.concat "; " (List.map Parser.string_of_token tokens))

let () =
  print_endline "--- Lisp Tokenizer Tests ---";
  run_test "(+ 1 2)";
  run_test "(define x (* 2 3))";
  run_test "()"
