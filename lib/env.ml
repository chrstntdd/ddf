open! Import

type visibility = Documented | Platform | Internal
type t = { name : string; doc : string; visibility : visibility }

let ddf_home =
  {
    name = "DDF_HOME";
    doc =
      "The store to use. Set it to a writable directory on the same volume as \
       the files you discard.";
    visibility = Documented;
  }

let xdg_data_home =
  {
    name = "XDG_DATA_HOME";
    doc = "Parent of the default store, when set.";
    visibility = Platform;
  }

let ddf_gc =
  {
    name = "DDF_GC";
    doc =
      "With no arguments, makes the process one silent GC pass over DDF_HOME.";
    visibility = Internal;
  }

let all = [ ddf_home; xdg_data_home; ddf_gc ]

let documented =
  List.filter
    (fun v ->
      match v.visibility with
      | Documented -> true
      | Platform | Internal -> false)
    all

let user_facing =
  List.filter
    (fun v ->
      match v.visibility with
      | Documented | Platform -> true
      | Internal -> false)
    all

let get (ctx : Ctx.t) v = ctx.getenv v.name
