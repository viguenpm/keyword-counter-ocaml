open Core

let is_ocaml_source (path : string) : bool =
  String.is_suffix path ~suffix:".ml" || String.is_suffix path ~suffix:".mli"

let list_files_rec (root : string) : string list =
  let rec fn acc dir =
    let entries =
      try Sys_unix.ls_dir dir with _ -> []
    in
    List.fold entries ~init:acc ~f:(fun acc name ->
      if String.equal name "." || String.equal name ".." then acc
      else
        let p = Filename.concat dir name in
        try
          match (Caml_unix.stat p).st_kind with
          | Caml_unix.S_REG -> p :: acc
          | Caml_unix.S_DIR -> fn acc p
          | _ -> acc
        with _ -> acc)
  in
  fn [] root |> List.rev

let read_file (path : string) : string =
  In_channel.read_all path

type state =
  | Normal
  | In_string
  | In_char
  | In_comment of int
  | In_comment_string of int

let strip_comments_and_strings (s : string) : string =
  let n = String.length s in
  let buf = Bytes.of_string s in

  let set i = if 0 <= i && i < n then Bytes.set buf i ' ' in
  let fn i = if i < n then Some s.[i] else None in

  let rec escape i next_state =
    set i;
    match fn (i+1) with
    | Some c when Char.is_digit c ->
        if i+1 < n then set (i+1);
        if i+2 < n then set (i+2);
        if i+3 < n then set (i+3);
        loop (i+4) next_state
    | Some 'x' ->
        if i+1 < n then set (i+1);
        if i+2 < n then set (i+2);
        if i+3 < n then set (i+3);
        loop (i+4) next_state
    | Some _ ->
        if i+1 < n then set (i+1);
        loop (i+2) next_state
    | None -> loop (i+1) next_state
  
  and loop i st =
    if i >= n then ()
    else match st with
      | Normal ->
        begin match (fn i, fn (i+1), fn (i+2)) with
        | (Some '(', Some '*', _) ->
            set i; set (i+1); loop (i+2) (In_comment 1)
        | (Some '"', _, _) ->
            set i; loop (i+1) In_string
        | (Some '\'', Some c1, Some '\'') 
          when not (Char.is_alphanum c1 || Char.equal c1 '_') ->
            set i; loop (i+1) In_char
        | (Some '\'', Some '\\', _) ->
            set i; loop (i+1) In_char
        | (Some '\'', Some c1, _) when Char.is_alphanum c1 || Char.equal c1 '_' ->
            set i; loop (i+1) Normal
        | _ ->
            loop (i+1) Normal
        end
      | In_string ->
        begin match fn i with
        | Some '"' -> set i; loop (i+1) Normal
        | Some '\\' -> escape i In_string
        | _ -> set i; loop (i+1) In_string
        end
      | In_char ->
        begin match fn i with
        | Some '\'' -> set i; loop (i+1) Normal
        | Some '\\' -> escape i In_char
        | _ -> set i; loop (i+1) In_char
        end
      | In_comment d ->
        set i;
        begin match (fn i, fn (i+1)) with
        | (Some '(', Some '*') ->
            set (i+1); loop (i+2) (In_comment (d+1))
        | (Some '*', Some ')') ->
            set (i+1);
            if d = 1 then loop (i+2) Normal
            else loop (i+2) (In_comment (d-1))
        | (Some '"', _) ->
            loop (i+1) (In_comment_string d)
        | _ ->
            loop (i+1) (In_comment d)
        end
      | In_comment_string d ->
        begin match fn i with
        | Some '"' -> set i; loop (i+1) (In_comment d)
        | Some '\\' -> escape i (In_comment_string d)
        | _ -> set i; loop (i+1) (In_comment_string d)
        end
  in
  loop 0 Normal;
  Bytes.to_string buf

let tokenize_identical (s : string) : string list =
  let is_identical c = Char.is_alphanum c || Char.equal c '_' in
  let b = Buffer.create 128 in
  let flush acc =
    if Buffer.length b = 0 then acc
    else
      let w = Buffer.contents b |> String.lowercase in
      Buffer.clear b; w :: acc
  in
  let rec fn i acc =
    if i >= String.length s then List.rev (flush acc)
    else
      let c = s.[i] in
      if is_identical c then (Buffer.add_char b c; fn (i+1) acc)
      else
        let acc' = flush acc in
        fn (i+1) acc'
  in
  fn 0 []
  