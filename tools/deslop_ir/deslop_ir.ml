(* Writes deslop-please's IR (docs/ir.md upstream) for a dune workspace, read
   from the typed trees dune leaves in [.cmt] files, so every name the
   compiler resolved carries its symbol.

   Symbols: a module is [Ddf.Store], a value [Ddf.Store.f], a type
   [Ddf.Store#t], and a field or constructor of it [Ddf.Store#t.items]. Types
   live in their own namespace in OCaml, so they get their own separator. *)

open Typedtree

let producer = "deslop-ir-ocaml"

(* dune names [Store] of library [ddf] [Ddf__Store], and every module of an
   executable [Dune__exe__M]. Executables share that prefix, so their modules
   are named after the package instead. *)
let canonical ~pkg name =
  let rec split acc i j =
    if j + 1 >= String.length name then
      List.rev (String.sub name i (String.length name - i) :: acc)
    else if Char.equal name.[j] '_' && Char.equal name.[j + 1] '_' then
      split (String.sub name i (j - i) :: acc) (j + 2) (j + 2)
    else split acc i (j + 1)
  in
  match split [] 0 0 with
  | "Dune" :: "exe" :: rest -> String.concat "." (pkg :: rest)
  | parts -> String.concat "." parts

type unit_ctx = {
  pkg : string;
  file : string;
  test : bool;
  exported : (string, unit) Hashtbl.t;
  idents : string Ident.Tbl.t;
  mutable top : Ir.node list;
  mutable defs : Ir.def list;
}

let line_of (loc : Location.t) = loc.loc_start.pos_lnum
let register u id symbol = Ident.Tbl.replace u.idents id symbol
let is_exported u symbol = Hashtbl.mem u.exported symbol
let add_def u d = u.defs <- d :: u.defs

let rec resolve u (p : Path.t) =
  match p with
  | Pident id -> (
      match Ident.Tbl.find_opt u.idents id with
      | Some s -> Some s
      | None ->
          if Ident.global id then Some (canonical ~pkg:u.pkg (Ident.name id))
          else None)
  | Pdot (m, s) -> Option.map (fun m -> m ^ "." ^ s) (resolve u m)
  | Papply _ | Pextra_ty _ -> None

let rec resolve_type u (p : Path.t) =
  match p with
  | Pident id -> Ident.Tbl.find_opt u.idents id
  | Pdot (m, s) -> Option.map (fun m -> m ^ "#" ^ s) (resolve u m)
  | Pextra_ty (t, Pcstr_ty c) ->
      Option.map (fun t -> t ^ "." ^ c) (resolve_type u t)
  | Papply _ | Pextra_ty (_, Pext_ty) -> None

let member u type_path name =
  Option.map (fun t -> t ^ "." ^ name) (resolve_type u type_path)

let label_symbol u (l : Data_types.label_description) =
  member u (Data_types.lbl_res_type_path l) l.lbl_name

let constructor_symbol u (c : Data_types.constructor_description) =
  member u (Data_types.cstr_res_type_path c) c.cstr_name

let written_path u p =
  let s = Path.name p in
  match String.index_opt s '.' with
  | None -> s
  | Some i ->
      canonical ~pkg:u.pkg (String.sub s 0 i)
      ^ String.sub s i (String.length s - i)

let rec typ u ~line ~depth (te : Types.type_expr) : Ir.typ =
  let sub = List.map (typ u ~line ~depth:(depth + 1)) in
  let mk ?symbol ?(args = []) name = { Ir.name; symbol; args; line } in
  if depth > 6 then mk "_"
  else
    match Types.get_desc te with
    | Tconstr (p, args, _) ->
        mk (written_path u p) ?symbol:(resolve_type u p) ~args:(sub args)
    | Tarrow (_, a, b, _) -> mk "->" ~args:(sub [ a; b ])
    | Ttuple parts -> mk "*" ~args:(sub (List.map snd parts))
    | Tvar (Some v) -> mk ("'" ^ v)
    | Tpoly (t, _) -> typ u ~line ~depth t
    | _ -> mk "_"

let typ u ~line te = typ u ~line ~depth:0 te

(* What the interface lets other modules name: the [.cmti]'s signature when
   there is one, else everything the implementation defines. *)
let rec collect_exports tbl prefix (sg : Types.signature) =
  let add s = Hashtbl.replace tbl s () in
  let add_labels t (lbls : Types.label_declaration list) =
    List.iter
      (fun (l : Types.label_declaration) -> add (t ^ "." ^ Ident.name l.ld_id))
      lbls
  in
  List.iter
    (function
      | Types.Sig_value (id, _, _) -> add (prefix ^ "." ^ Ident.name id)
      | Sig_type (id, decl, _, _) -> (
          let t = prefix ^ "#" ^ Ident.name id in
          add t;
          match decl.type_kind with
          | Type_record (lbls, _) -> add_labels t lbls
          | Type_variant (cstrs, _) ->
              List.iter
                (fun (c : Types.constructor_declaration) ->
                  let cs = t ^ "." ^ Ident.name c.cd_id in
                  add cs;
                  match c.cd_args with
                  | Cstr_record lbls -> add_labels cs lbls
                  | Cstr_tuple _ -> ())
                cstrs
          | Type_abstract _ | Type_open | Type_external _ -> ())
      | Sig_module (id, _, md, _, _) -> (
          let m = prefix ^ "." ^ Ident.name id in
          add m;
          match md.md_type with
          | Mty_signature s -> collect_exports tbl m s
          | Mty_ident _ | Mty_functor _ | Mty_alias _ -> ())
      | Sig_typext _ | Sig_modtype _ | Sig_class _ | Sig_class_type _ -> ())
    sg

let is_operator name =
  match name.[0] with
  | 'a' .. 'z' | 'A' .. 'Z' | '_' -> false
  | _ -> true
  | exception Invalid_argument _ -> false

let constant_text : Asttypes.constant -> string = function
  | Const_int i -> Int.to_string i
  | Const_char c -> Printf.sprintf "%C" c
  | Const_string (s, _, _) -> Printf.sprintf "%S" s
  | Const_float f -> f
  | Const_int32 i -> Int32.to_string i ^ "l"
  | Const_int64 i -> Int64.to_string i ^ "L"
  | Const_nativeint i -> Nativeint.to_string i ^ "n"

(* A format string literal is typed as a tree of [CamlinternalFormatBasics]
   constructors; the source wrote one literal. *)
let is_format (c : Data_types.constructor_description) =
  String.equal
    (Path.name (Data_types.cstr_res_type_path c))
    "CamlinternalFormatBasics.format6"

let longident (lid : Longident.t Location.loc) =
  String.concat "." (Longident.flatten lid.txt)

let immediate_subexpressions e =
  let acc = ref [] in
  let it =
    { Tast_iterator.default_iterator with expr = (fun _ e -> acc := e :: !acc) }
  in
  Tast_iterator.default_iterator.expr it e;
  List.rev !acc

let other_name = function
  | Texp_send _ -> "send"
  | Texp_new _ -> "new"
  | Texp_instvar _ -> "instvar"
  | Texp_setinstvar _ -> "setinstvar"
  | Texp_override _ -> "override"
  | Texp_object _ -> "object"
  | Texp_pack _ -> "pack"
  | Texp_letop _ -> "letop"
  | Texp_unreachable -> "unreachable"
  | Texp_extension_constructor _ -> "extension_constructor"
  | Texp_atomic_loc _ -> "atomic_loc"
  | Texp_struct_item _ -> "struct_item"
  | _ -> "expression"

(* A pattern's parts: a [let] for each name it binds, and what it names, so a
   constructor or field matched on still counts as a use. *)
let pattern_parts u p =
  let acc = ref [] in
  let push n = acc := n :: !acc in
  let pat : type k. Tast_iterator.iterator -> k general_pattern -> unit =
   fun sub p ->
    let line = line_of p.pat_loc in
    (match p.pat_desc with
    | Tpat_var (id, _, _) -> push (Ir.node Let ~line ~name:(Ident.name id))
    | Tpat_alias (_, id, _, _, _) ->
        push (Ir.node Let ~line ~name:(Ident.name id))
    | Tpat_construct (lid, c, _, _) ->
        push
          (Ir.node Name ~line ~name:(longident lid)
             ?symbol:(constructor_symbol u c))
    | Tpat_record (fields, _) ->
        List.iter
          (fun (lid, l, _) ->
            push
              (Ir.node Name ~line ~name:(longident lid)
                 ?symbol:(label_symbol u l)))
          fields
    | Tpat_constant c -> push (Ir.node Lit ~line ~name:(constant_text c))
    | _ -> ());
    Tast_iterator.default_iterator.pat sub p
  in
  let it = { Tast_iterator.default_iterator with pat } in
  it.pat it p;
  List.rev !acc

let rec expr u e : Ir.node =
  let line = line_of e.exp_loc in
  let node ?name ?symbol kind children =
    Ir.node kind ~line ?name ?symbol ~children
  in
  let exprs = List.map (expr u) in
  match e.exp_desc with
  | Texp_ident ((Pident id as p), _, _)
    when Option.is_none (resolve u p) && not (Ident.global id) ->
      node Local ~name:(Ident.name id) []
  | Texp_ident (p, lid, _) ->
      node Name ~name:(longident lid) ?symbol:(resolve u p) []
  | Texp_constant c -> node Lit ~name:(constant_text c) []
  | Texp_let (_, vbs, body) ->
      node Block (List.map (binding u) vbs @ [ expr u body ])
  | Texp_function (params, body) -> closure u ~line params body
  | Texp_apply ({ exp_desc = Texp_ident (p, lid, _); _ }, args)
    when is_operator (Path.last p) -> (
      let args = applied u args in
      match (Path.last p, args) with
      | "|>", [ x; f ] -> node Call [ f; x ]
      | "@@", [ f; x ] -> node Call [ f; x ]
      | _ -> node Op ~name:(longident lid) args)
  | Texp_apply (f, args) -> node Call (expr u f :: applied u args)
  | Texp_match (scrutinee, cases, effects, _) ->
      node Branch
        ((expr u scrutinee :: List.map (arm u) cases) @ List.map (arm u) effects)
  | Texp_try (body, cases, effects) ->
      node Op ~name:"try"
        ((expr u body :: List.map (arm u) cases) @ List.map (arm u) effects)
  | Texp_tuple parts -> node Other ~name:"tuple" (exprs (List.map snd parts))
  | Texp_construct (_, c, [ _; { exp_desc = Texp_constant s; _ } ])
    when is_format c ->
      node Lit ~name:(constant_text s) []
  | Texp_construct (lid, c, []) ->
      node Name ~name:(longident lid) ?symbol:(constructor_symbol u c) []
  | Texp_construct (lid, c, args) ->
      node Call
        (node Name ~name:(longident lid) ?symbol:(constructor_symbol u c) []
        :: exprs args)
  | Texp_variant (label, arg) ->
      node Other ~name:("`" ^ label) (exprs (Option.to_list arg))
  | Texp_record { fields; extended_expression; _ } -> (
      let inits =
        Array.to_list fields
        |> List.filter_map (fun ((l : Data_types.label_description), def) ->
            match def with
            | Overridden (lid, v) ->
                Some
                  (node Init ~name:(longident lid) ?symbol:(label_symbol u l)
                     [ expr u v ])
            | Kept _ -> None)
      in
      let rest =
        Option.to_list extended_expression
        |> List.map (fun base -> node Other ~name:".." [ expr u base ])
      in
      match Types.get_desc e.exp_type with
      | Tconstr (p, _, _) ->
          node New ~name:(written_path u p) ?symbol:(resolve_type u p)
            (inits @ rest)
      | _ -> node New ~name:"record" (inits @ rest))
  | Texp_field (r, lid, l) ->
      node Field ~name:(longident lid) ?symbol:(label_symbol u l) [ expr u r ]
  | Texp_setfield (r, lid, l, v) ->
      node Assign
        [
          node Field ~name:(longident lid) ?symbol:(label_symbol u l)
            [ expr u r ];
          expr u v;
        ]
  | Texp_array (_, es) -> node Other ~name:"array" (exprs es)
  | Texp_ifthenelse (c, a, b) ->
      node Branch (exprs (c :: a :: Option.to_list b))
  | Texp_sequence _ -> node Block (exprs (sequence e))
  | Texp_while (c, body) -> node Loop [ expr u c; expr u body ]
  | Texp_for (id, _, lo, hi, _, body) ->
      node Loop
        [
          node Other ~name:"range" (exprs [ lo; hi ]);
          node Let ~name:(Ident.name id) [];
          expr u body;
        ]
  | Texp_assert (c, _) -> node Op ~name:"assert" [ expr u c ]
  | Texp_lazy l -> node Op ~name:"lazy" [ expr u l ]
  | desc ->
      node Other ~name:(other_name desc) (exprs (immediate_subexpressions e))

and sequence e =
  match e.exp_desc with
  | Texp_sequence (a, b) -> sequence a @ sequence b
  | _ -> [ e ]

and applied u args =
  List.filter_map
    (function _, Arg e -> Some (expr u e) | _, Omitted () -> None)
    args

and binding u vb =
  let line = line_of vb.vb_loc in
  match vb.vb_pat.pat_desc with
  | Tpat_var (id, _, _) ->
      Ir.node Let ~line ~name:(Ident.name id) ~children:[ expr u vb.vb_expr ]
  | _ ->
      Ir.node Bind ~line
        ~children:
          [
            expr u vb.vb_expr;
            Ir.node Group ~line ~children:(pattern_parts u vb.vb_pat);
          ]

and arm : type k. unit_ctx -> k case -> Ir.node =
 fun u c ->
  let line = line_of c.c_lhs.pat_loc in
  let pattern = Ir.node Group ~line ~children:(pattern_parts u c.c_lhs) in
  let guard = Option.to_list (Option.map (expr u) c.c_guard) in
  Ir.node Other ~line ~name:"arm"
    ~children:((pattern :: guard) @ [ expr u c.c_rhs ])

and param_lets u params =
  List.concat_map
    (fun fp ->
      let line = line_of fp.fp_loc in
      match fp.fp_kind with
      | Tparam_pat p ->
          Ir.node Let ~line ~name:(Ident.name fp.fp_param) :: pattern_lets u p
      | Tparam_optional_default (p, default) ->
          Ir.node Let ~line ~name:(Ident.name fp.fp_param)
            ~children:[ expr u default ]
          :: pattern_lets u p)
    params

and pattern_lets u p =
  match p.pat_desc with
  | Tpat_var _ -> []
  | _ ->
      [
        Ir.node Bind ~line:(line_of p.pat_loc)
          ~children:
            [
              Ir.node Group ~line:(line_of p.pat_loc)
                ~children:(pattern_parts u p);
            ];
      ]

(* A def's parameters are its [params]; only what a parameter's pattern takes
   apart is code in its body. *)
and param_patterns u params =
  List.concat_map
    (fun fp ->
      match fp.fp_kind with
      | Tparam_pat p | Tparam_optional_default (p, _) -> pattern_lets u p)
    params

and function_body u ~line = function
  | Tfunction_body b -> expr u b
  | Tfunction_cases { cases; param; _ } ->
      Ir.node Branch ~line
        ~children:
          (Ir.node Local ~line ~name:(Ident.name param)
          :: List.map (arm u) cases)

and closure u ~line params body =
  Ir.node Closure ~line
    ~children:(param_lets u params @ [ function_body u ~line body ])

let params u fps =
  List.map
    (fun fp ->
      let ptype =
        match fp.fp_kind with
        | Tparam_pat p | Tparam_optional_default (p, _) ->
            Some (typ u ~line:(line_of fp.fp_loc) p.pat_type)
      in
      { Ir.pname = Ident.name fp.fp_param; ptype; receiver = false })
    fps

(* OCaml has no methods; its idiom is a module that defines [t] with the
   functions that work on it. One that takes a [t] first is written for [t],
   that parameter its receiver, as a method is for its class. One that
   returns a [t] it builds is its constructor. *)
type owner = Method of string | Constructor of string | Free

let rec builds symbol (n : Ir.node) =
  (match (n.kind, n.symbol) with
    | New, Some s -> String.equal s symbol
    | _ -> false)
  || List.exists (builds symbol) n.children

let owner ~modsym ~(params : Ir.param list) ~(returns : Ir.typ) ~body =
  let own = function
    | Some symbol ->
        let prefix = modsym ^ "#" in
        String.starts_with ~prefix symbol
        && not (String.contains_from symbol (String.length prefix) '.')
    | None -> false
  in
  match params with
  | { ptype = Some { symbol = Some t; _ }; _ } :: _ when own (Some t) ->
      Method t
  | _ -> (
      match returns.symbol with
      | Some t when own (Some t) && builds t body -> Constructor t
      | Some _ | None -> Free)

let rec returned te ~arity =
  match Types.get_desc te with
  | Tarrow (_, _, result, _) when arity > 0 -> returned result ~arity:(arity - 1)
  | Tpoly (t, _) -> returned t ~arity
  | _ -> te

let rec strip_constraint me =
  match me.mod_desc with
  | Tmod_constraint (inner, _, _, _) -> strip_constraint inner
  | _ -> me

let rec functor_body me =
  match (strip_constraint me).mod_desc with
  | Tmod_functor (_, body) -> functor_body body
  | _ -> strip_constraint me

let is_alias mb =
  match (strip_constraint mb.mb_expr).mod_desc with
  | Tmod_ident _ -> true
  | _ -> false

let bound_symbols ~modsym si =
  let module_symbol mb =
    match mb.mb_id with
    | Some id when not (is_alias mb) -> Some (modsym ^ "." ^ Ident.name id)
    | Some _ | None -> None
  in
  match si.str_desc with
  | Tstr_value (_, vbs) ->
      List.filter_map
        (fun vb ->
          match vb.vb_pat.pat_desc with
          | Tpat_var (_, name, _) -> Some (modsym ^ "." ^ name.txt)
          | _ -> None)
        vbs
  | Tstr_primitive vd -> [ modsym ^ "." ^ vd.val_name.txt ]
  | Tstr_type (_, decls) ->
      List.map (fun d -> modsym ^ "#" ^ d.typ_name.txt) decls
  | Tstr_module mb -> Option.to_list (module_symbol mb)
  | Tstr_recmodule mbs -> List.filter_map module_symbol mbs
  | _ -> []

(* A name bound again shadows the one before, and both are defs. The last
   keeps the plain symbol, since it is the one other modules name; each
   before it gets [/n]. *)
let claimer bound =
  let remaining = Hashtbl.create 16 in
  List.iter
    (fun s ->
      Hashtbl.replace remaining s
        (1 + Option.value ~default:0 (Hashtbl.find_opt remaining s)))
    bound;
  fun s ->
    match Hashtbl.find_opt remaining s with
    | Some n when n > 1 ->
        Hashtbl.replace remaining s (n - 1);
        s ^ "/" ^ Int.to_string (n - 1)
    | Some _ | None -> s

let rec structure u ~modsym (str : structure) =
  let claim = claimer (List.concat_map (bound_symbols ~modsym) str.str_items) in
  List.iter (structure_item u ~modsym ~claim) str.str_items

and structure_item u ~modsym ~claim si =
  match si.str_desc with
  | Tstr_value (_, vbs) ->
      let named =
        List.map
          (fun vb ->
            match vb.vb_pat.pat_desc with
            | Tpat_var (id, name, _) ->
                let symbol = claim (modsym ^ "." ^ name.txt) in
                register u id symbol;
                (vb, Some symbol)
            | _ -> (vb, None))
          vbs
      in
      List.iter (fun (vb, symbol) -> value_binding u ~modsym ~symbol vb) named
  | Tstr_eval (e, _) -> u.top <- expr u e :: u.top
  | Tstr_primitive vd ->
      let symbol = claim (modsym ^ "." ^ vd.val_name.txt) in
      register u vd.val_id symbol;
      add_def u
        (Ir.def Function ~symbol ~name:vd.val_name.txt ~in_:modsym ~file:u.file
           ~line:(line_of vd.val_loc) ~exported:(is_exported u symbol))
  | Tstr_type (_, decls) ->
      let named =
        List.map
          (fun d ->
            let tsym = claim (modsym ^ "#" ^ d.typ_name.txt) in
            register u d.typ_id tsym;
            (d, tsym))
          decls
      in
      List.iter (fun (d, tsym) -> type_declaration u ~modsym ~tsym d) named
  | Tstr_module mb -> module_binding u ~modsym ~claim mb
  | Tstr_recmodule mbs ->
      let named =
        List.map
          (fun mb ->
            match mb.mb_id with
            | Some id when not (is_alias mb) ->
                let symbol = claim (modsym ^ "." ^ Ident.name id) in
                register u id symbol;
                (mb, Some symbol)
            | Some _ | None -> (mb, None))
          mbs
      in
      List.iter
        (fun (mb, symbol) -> module_binding u ~modsym ~claim ?symbol mb)
        named
  | Tstr_include { incl_mod; _ } -> (
      match (strip_constraint incl_mod).mod_desc with
      | Tmod_structure s -> structure u ~modsym s
      | _ -> ())
  | Tstr_typext _ | Tstr_exception _ | Tstr_modtype _ | Tstr_open _
  | Tstr_class _ | Tstr_class_type _ | Tstr_attribute _ ->
      ()

and value_binding u ~modsym ~symbol vb =
  let line = line_of vb.vb_loc in
  match (vb.vb_pat.pat_desc, symbol) with
  | Tpat_var (_, name, _), Some symbol ->
      let d =
        match vb.vb_expr.exp_desc with
        | Texp_function (fps, fbody) ->
            let params = params u fps in
            let arity =
              List.length fps
              +
              match fbody with
              | Tfunction_cases _ -> 1
              | Tfunction_body _ -> 0
            in
            let returns = typ u ~line (returned vb.vb_expr.exp_type ~arity) in
            let body =
              Ir.node Block ~line
                ~children:
                  (param_patterns u fps @ [ function_body u ~line fbody ])
            in
            let of_, params, constructor =
              match owner ~modsym ~params ~returns ~body with
              | Method t -> (
                  match params with
                  | first :: rest ->
                      (Some t, { first with receiver = true } :: rest, false)
                  | [] -> (Some t, params, false))
              | Constructor t -> (Some t, params, true)
              | Free -> (None, params, false)
            in
            Ir.def Function ?of_ ~params ~constructor ~typ:returns ~body ~symbol
              ~name:name.txt
        | _ ->
            Ir.def Constant
              ~typ:(typ u ~line vb.vb_expr.exp_type)
              ~body:(expr u vb.vb_expr) ~symbol ~name:name.txt
      in
      add_def u
        {
          d with
          in_ = Some modsym;
          file = Some u.file;
          line = Some line;
          exported = is_exported u symbol;
        }
  | _ -> u.top <- binding u vb :: u.top

and type_declaration u ~modsym ~tsym d =
  let line = line_of d.typ_loc in
  let field ~of_ ~prefix (ld : label_declaration) =
    let symbol = of_ ^ "." ^ ld.ld_name.txt in
    Ir.def Field_def ~symbol
      ~name:(prefix ^ "." ^ ld.ld_name.txt)
      ~in_:modsym ~of_ ~file:u.file ~line:(line_of ld.ld_loc)
      ~exported:(is_exported u symbol)
      ~typ:(typ u ~line:(line_of ld.ld_loc) ld.ld_type.ctyp_type)
  in
  add_def u
    (Ir.def Type ~symbol:tsym ~name:d.typ_name.txt ~in_:modsym ~file:u.file
       ~line ~exported:(is_exported u tsym)
       ?typ:(Option.map (fun ct -> typ u ~line ct.ctyp_type) d.typ_manifest));
  match d.typ_kind with
  | Ttype_record lds ->
      List.iter
        (fun ld -> add_def u (field ~of_:tsym ~prefix:d.typ_name.txt ld))
        lds
  | Ttype_variant cds ->
      List.iter
        (fun cd ->
          let csym = tsym ^ "." ^ cd.cd_name.txt in
          add_def u
            (Ir.def Variant ~symbol:csym
               ~name:(d.typ_name.txt ^ "." ^ cd.cd_name.txt)
               ~in_:modsym ~of_:tsym ~file:u.file ~line:(line_of cd.cd_loc)
               ~exported:(is_exported u csym));
          match cd.cd_args with
          | Cstr_record lds ->
              List.iter
                (fun ld ->
                  add_def u
                    (field ~of_:csym
                       ~prefix:(d.typ_name.txt ^ "." ^ cd.cd_name.txt)
                       ld))
                lds
          | Cstr_tuple _ -> ())
        cds
  | Ttype_abstract | Ttype_open | Ttype_external _ -> ()

and module_binding u ~modsym ~claim ?symbol mb =
  match mb.mb_id with
  | None -> ()
  | Some id -> (
      let symbol =
        match symbol with
        | Some s -> s
        | None when is_alias mb -> modsym ^ "." ^ Ident.name id
        | None -> claim (modsym ^ "." ^ Ident.name id)
      in
      let module_def () =
        register u id symbol;
        add_def u
          (Ir.def Module ~symbol ~name:(Ident.name id) ~in_:modsym ~file:u.file
             ~line:(line_of mb.mb_loc) ~exported:(is_exported u symbol))
      in
      match (strip_constraint mb.mb_expr).mod_desc with
      | Tmod_ident (p, _) ->
          (* An alias defines nothing: uses through it name what it stands for. *)
          Option.iter (register u id) (resolve u p)
      | Tmod_structure s ->
          module_def ();
          structure u ~modsym:symbol s
      | Tmod_functor _ -> (
          module_def ();
          match (functor_body mb.mb_expr).mod_desc with
          | Tmod_structure s -> structure u ~modsym:symbol s
          | _ -> ())
      | Tmod_apply _ | Tmod_apply_unit _ | Tmod_unpack _ | Tmod_constraint _ ->
          module_def ())

let count_lines path =
  In_channel.with_open_bin path In_channel.input_all
  |> String.fold_left (fun n c -> if Char.equal c '\n' then n + 1 else n) 0

let is_test_path path =
  String.starts_with ~prefix:"test/" path
  || String.starts_with ~prefix:"tests/" path
  || List.exists (String.equal "test") (String.split_on_char '/' path)

(* [lib/.ddf.objs/byte/ddf__Store.cmt] belongs to [ddf]. *)
let package_of_cmt path =
  let objs = Filename.basename (Filename.dirname (Filename.dirname path)) in
  let strip suffix s =
    if String.ends_with ~suffix s then
      Some (String.sub s 0 (String.length s - String.length suffix))
    else None
  in
  match (strip ".objs" objs, strip ".eobjs" objs) with
  | (Some name, _ | None, Some name) when String.starts_with ~prefix:"." name ->
      Some (String.sub name 1 (String.length name - 1))
  | _ -> None

let rec find_cmts dir =
  match Sys.readdir dir with
  | exception Sys_error _ -> []
  | entries ->
      Array.to_list entries |> List.sort String.compare
      |> List.concat_map (fun e ->
          let path = Filename.concat dir e in
          if Sys.is_directory path then find_cmts path
          else if
            Filename.check_suffix e ".cmt"
            && String.equal (Filename.basename dir) "byte"
            && Option.is_some (package_of_cmt path)
          then [ path ]
          else [])

type unit_ir = { pkg : string; file : Ir.file; defs : Ir.def list }

let read_unit cmt_path =
  let cmt = Cmt_format.read_cmt cmt_path in
  match (package_of_cmt cmt_path, cmt.cmt_sourcefile, cmt.cmt_annots) with
  | Some pkg, Some source, Implementation str when Sys.file_exists source ->
      let modsym = canonical ~pkg cmt.cmt_modname in
      let exported = Hashtbl.create 64 in
      let cmti = Filename.remove_extension cmt_path ^ ".cmti" in
      (match Sys.file_exists cmti with
      | true -> (
          match (Cmt_format.read_cmt cmti).cmt_annots with
          | Interface sg -> collect_exports exported modsym sg.sig_type
          | _ -> collect_exports exported modsym str.str_type)
      | false -> collect_exports exported modsym str.str_type);
      let test = is_test_path source in
      let u =
        {
          pkg;
          file = source;
          test;
          exported;
          idents = Ident.Tbl.create 64;
          top = [];
          defs = [];
        }
      in
      structure u ~modsym str;
      let name = List.rev (String.split_on_char '.' modsym) |> List.hd in
      let module_def =
        Ir.def Module ~symbol:modsym ~name ~in_:pkg ~file:source ~line:1
          ~exported:true ~test
      in
      Some
        {
          pkg;
          file =
            {
              path = source;
              lines = count_lines source;
              module_ = modsym;
              test;
              body = Ir.node Block ~line:1 ~children:(List.rev u.top);
            };
          defs = module_def :: List.rev u.defs;
        }
  | _ -> None

let () =
  let build_dir =
    if Array.length Sys.argv > 1 then Sys.argv.(1) else "_build/default"
  in
  let units = List.filter_map read_unit (find_cmts build_dir) in
  let packages =
    List.sort_uniq String.compare (List.map (fun (u : unit_ir) -> u.pkg) units)
    |> List.map (fun pkg ->
        let test =
          List.for_all
            (fun (u : unit_ir) -> (not (String.equal u.pkg pkg)) || u.file.test)
            units
        in
        Ir.def Package ~symbol:pkg ~name:pkg ~language:"ocaml" ~test)
  in
  Ir.output stdout ~producer
    ~files:(List.map (fun (u : unit_ir) -> u.file) units)
    ~defs:(packages @ List.concat_map (fun (u : unit_ir) -> u.defs) units)
