(* Polymorphic comparison type-checks on any value and compares runtime
   representations, so it silently accepts closures, cyclic values and types
   whose equality is not structural. As in Base, these names are int-only:
   any other type needs its own equal or compare. *)

let ( = ) = Int.equal
let ( <> ) a b = not (Int.equal a b)
let ( < ) (a : int) b = Stdlib.( < ) a b
let ( > ) (a : int) b = Stdlib.( > ) a b
let ( <= ) (a : int) b = Stdlib.( <= ) a b
let ( >= ) (a : int) b = Stdlib.( >= ) a b
let compare = Int.compare
let min = Int.min
let max = Int.max

module Float = struct
  include Float

  (** Comparison operators for floats, for use as [Float.O.(a < b)]. *)
  module O = struct
    let ( = ) = Float.equal
    let ( < ) (a : float) b = Stdlib.( < ) a b
    let ( > ) (a : float) b = Stdlib.( > ) a b
    let ( <= ) (a : float) b = Stdlib.( <= ) a b
    let ( >= ) (a : float) b = Stdlib.( >= ) a b
  end
end

(* A shadowed name below is a polymorphic variant, not a function, so a call
   fails to type-check and the error names the replacement. These are the
   comparisons that are polymorphic underneath and the functions that raise
   on an empty input. *)
module List = struct
  include List

  let mem ~equal x list = List.exists (equal x) list
  let assoc = `Use_find_map
  let mem_assoc = `Use_exists
  let hd = `Use_a_pattern_match
  let tl = `Use_a_pattern_match
  let nth = `Use_nth_opt
  let find = `Use_find_opt
end

module Option = struct
  include Option

  let get = `Use_a_pattern_match
end

module Hashtbl = struct
  include Hashtbl

  let create = `Use_a_Hashtbl_Make_table_such_as_Ids_Table
end
