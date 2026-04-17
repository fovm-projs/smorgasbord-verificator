type oslik_file =
  | Functions
  | Types

let get_filename = function
  | Functions -> "functions.ok"
  | Types -> "types.ok"

let file_to_parse file =
  let base_dir = Filename.concat (Sys.getcwd ()) "oslik" in
  Filename.concat base_dir (get_filename file)

