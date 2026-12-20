type typ = {
  name : string;
  symbol : string option;
  args : typ list;
  line : int;
}

type kind =
  | Name
  | Local
  | Lit
  | Field
  | Call
  | New
  | Init
  | Assign
  | Group
  | Let
  | Bind
  | Block
  | Branch
  | Loop
  | Closure
  | Op
  | Other

type node = {
  kind : kind;
  line : int;
  name : string option;
  symbol : string option;
  children : node list;
}

type def_kind =
  | Package
  | Module
  | Type
  | Function
  | Field_def
  | Variant
  | Constant

type param = { pname : string; ptype : typ option; receiver : bool }

type def = {
  symbol : string;
  kind : def_kind;
  name : string;
  in_ : string option;
  of_ : string option;
  file : string option;
  line : int option;
  language : string option;
  test : bool;
  exported : bool;
  constructor : bool;
  typ : typ option;
  params : param list;
  body : node option;
}

type file = {
  path : string;
  lines : int;
  module_ : string;
  test : bool;
  body : node;
}

let node ?name ?symbol ?(children = []) kind ~line =
  { kind; line; name; symbol; children }

let def ?in_ ?of_ ?file ?line ?language ?(test = false) ?(exported = false)
    ?(constructor = false) ?typ ?(params = []) ?body kind ~symbol ~name =
  {
    symbol;
    kind;
    name;
    in_;
    of_;
    file;
    line;
    language;
    test;
    exported;
    constructor;
    typ;
    params;
    body;
  }

let kind_name = function
  | Name -> "name"
  | Local -> "local"
  | Lit -> "lit"
  | Field -> "field"
  | Call -> "call"
  | New -> "new"
  | Init -> "init"
  | Assign -> "assign"
  | Group -> "group"
  | Let -> "let"
  | Bind -> "bind"
  | Block -> "block"
  | Branch -> "branch"
  | Loop -> "loop"
  | Closure -> "closure"
  | Op -> "op"
  | Other -> "other"

let def_kind_name = function
  | Package -> "package"
  | Module -> "module"
  | Type -> "type"
  | Function -> "function"
  | Field_def -> "field"
  | Variant -> "variant"
  | Constant -> "constant"

(* JSON Lines, leaving out every field that is empty, false or absent, as the
   IR's encoding asks. *)
module Json = struct
  type t =
    | Str of string
    | Int of int
    | Bool of bool
    | List of t list
    | Obj of (string * t option) list

  let escape buf s =
    String.iter
      (fun c ->
        match c with
        | '"' -> Buffer.add_string buf "\\\""
        | '\\' -> Buffer.add_string buf "\\\\"
        | '\n' -> Buffer.add_string buf "\\n"
        | '\r' -> Buffer.add_string buf "\\r"
        | '\t' -> Buffer.add_string buf "\\t"
        | c when Char.code c < 0x20 ->
            Printf.bprintf buf "\\u%04x" (Char.code c)
        | c -> Buffer.add_char buf c)
      s

  let is_empty = function
    | Bool false | List [] -> true
    | Str _ | Int _ | Bool true | List _ | Obj _ -> false

  let rec write buf = function
    | Str s ->
        Buffer.add_char buf '"';
        escape buf s;
        Buffer.add_char buf '"'
    | Int i -> Buffer.add_string buf (Int.to_string i)
    | Bool b -> Buffer.add_string buf (Bool.to_string b)
    | List l ->
        Buffer.add_char buf '[';
        List.iteri
          (fun i v ->
            if i > 0 then Buffer.add_char buf ',';
            write buf v)
          l;
        Buffer.add_char buf ']'
    | Obj fields ->
        let present =
          List.filter_map
            (function
              | k, Some v when not (is_empty v) -> Some (k, v)
              | _, (Some _ | None) -> None)
            fields
        in
        Buffer.add_char buf '{';
        List.iteri
          (fun i (k, v) ->
            if i > 0 then Buffer.add_char buf ',';
            write buf (Str k);
            Buffer.add_char buf ':';
            write buf v)
          present;
        Buffer.add_char buf '}'
end

let str s = Some (Json.Str s)
let opt_str = Option.map (fun s -> Json.Str s)
let flag b = Some (Json.Bool b)

let rec typ_json (t : typ) =
  Json.Obj
    [
      ("name", str t.name);
      ("symbol", opt_str t.symbol);
      ("args", Some (List (List.map typ_json t.args)));
      ("line", Some (Int t.line));
    ]

let rec node_json (n : node) =
  Json.Obj
    [
      ("kind", str (kind_name n.kind));
      ("line", Some (Int n.line));
      ("name", opt_str n.name);
      ("symbol", opt_str n.symbol);
      ("children", Some (List (List.map node_json n.children)));
    ]

let param_json p =
  Json.Obj
    [
      ("name", str p.pname);
      ("type", Option.map typ_json p.ptype);
      ("receiver", flag p.receiver);
    ]

let def_json (d : def) =
  Json.Obj
    [
      ("symbol", str d.symbol);
      ("kind", str (def_kind_name d.kind));
      ("name", str d.name);
      ("in", opt_str d.in_);
      ("of", opt_str d.of_);
      ("file", opt_str d.file);
      ("line", Option.map (fun l -> Json.Int l) d.line);
      ("language", opt_str d.language);
      ("test", flag d.test);
      ("exported", flag d.exported);
      ("constructor", flag d.constructor);
      ("type", Option.map typ_json d.typ);
      ("params", Some (List (List.map param_json d.params)));
      ("body", Option.map node_json d.body);
    ]

let file_json (f : file) =
  Json.Obj
    [
      ("path", str f.path);
      ("lines", Some (Int f.lines));
      ("module", str f.module_);
      ("test", flag f.test);
      ("body", Some (node_json f.body));
    ]

let output oc ~producer ~files ~defs =
  let line json =
    let buf = Buffer.create 256 in
    Json.write buf json;
    Buffer.add_char buf '\n';
    Buffer.output_buffer oc buf
  in
  line (Obj [ ("version", Some (Int 0)); ("producer", str producer) ]);
  List.iter (fun f -> line (Obj [ ("file", Some (file_json f)) ])) files;
  List.iter (fun d -> line (Obj [ ("def", Some (def_json d)) ])) defs
