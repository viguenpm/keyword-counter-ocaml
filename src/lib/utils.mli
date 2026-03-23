(** Return true if the path is an OCaml source file. *)
val is_ocaml_source : string -> bool

(** Recursively list all files under root. *)
val list_files_rec : string -> string list

(** Read the file as a string. *)
val read_file : string -> string

(** Remove comments and string/char symbols from OCaml source string. *)
val strip_comments_and_strings : string -> string

(** Tokenize s into lowercase words formed from characters and underscore. *)
val tokenize_identical : string -> string list
