A small workspace with the slop deslop-please looks for: a record whose fields
another module works on, and a module that hides a helper behind its interface.

  $ mkdir -p src
  $ echo '(lang dune 3.0)' > dune-project
  $ echo '(library (name app))' > src/dune
  $ cat > src/run_queue.ml <<'EOF'
  > type t = { mutable items : int array; mutable head : int; limit : int }
  > let create limit = { items = Array.make limit 0; head = 0; limit }
  > let full q = q.head >= q.limit
  > EOF
  $ cat > src/sched.ml <<'EOF'
  > let next (q : Run_queue.t) =
  >   let task = q.items.(q.head) in
  >   q.head <- q.head + 1;
  >   Printf.printf "%d\n" task
  > EOF
  $ cat > src/hidden.ml <<'EOF'
  > let helper x = x + 1
  > let api x = helper x
  > EOF
  $ echo 'val api : int -> int' > src/hidden.mli
  $ cat > src/shadow.ml <<'EOF'
  > let f x = x
  > let f x = f x + 1
  > EOF
  $ dune build --root . 2>&1
  $ ../deslop_ir.exe > ir.jsonl

Modules are named as code outside the library names them, not as dune mangles
them, and each file belongs to its module.

  $ grep -o '"file":{"path":"src/[a-z_]*.ml","lines":[0-9]*,"module":"[^"]*"' ir.jsonl
  "file":{"path":"src/hidden.ml","lines":2,"module":"App.Hidden"
  "file":{"path":"src/run_queue.ml","lines":3,"module":"App.Run_queue"
  "file":{"path":"src/sched.ml","lines":4,"module":"App.Sched"
  "file":{"path":"src/shadow.ml","lines":2,"module":"App.Shadow"
  $ grep -o '{"symbol":"app","kind":"package","name":"app","language":"ocaml"}' ir.jsonl
  {"symbol":"app","kind":"package","name":"app","language":"ocaml"}

A record's fields belong to its type. A function that takes the type first is
written for it, with that parameter its receiver; one that builds and returns
it is its constructor.

  $ grep -o '"symbol":"App.Run_queue#t.head","kind":"field","name":"t.head","in":"App.Run_queue","of":"App.Run_queue#t"' ir.jsonl
  "symbol":"App.Run_queue#t.head","kind":"field","name":"t.head","in":"App.Run_queue","of":"App.Run_queue#t"
  $ grep -o '"symbol":"App.Run_queue.full",.*"params":\[{"name":"q","type":{"name":"t","symbol":"App.Run_queue#t","line":3},"receiver":true}' ir.jsonl | grep -o '"of":"[^"]*"'
  "of":"App.Run_queue#t"
  $ grep -o '"symbol":"App.Run_queue.create",[^[]*"constructor":true' ir.jsonl
  "symbol":"App.Run_queue.create","kind":"function","name":"create","in":"App.Run_queue","of":"App.Run_queue#t","file":"src/run_queue.ml","line":2,"exported":true,"constructor":true

Another module's use of a field carries the field's symbol, and a write is an
assign to it.

  $ grep -o '{"kind":"assign","line":3,"children":\[{"kind":"field","line":3,"name":"head","symbol":"App.Run_queue#t.head"' ir.jsonl
  {"kind":"assign","line":3,"children":[{"kind":"field","line":3,"name":"head","symbol":"App.Run_queue#t.head"

What the interface leaves out is not exported.

  $ grep -o '"symbol":"App.Hidden.[a-z]*","kind":"function","name":"[a-z]*","in":"App.Hidden","file":"src/hidden.ml","line":[0-9],"exported":true' ir.jsonl
  "symbol":"App.Hidden.api","kind":"function","name":"api","in":"App.Hidden","file":"src/hidden.ml","line":2,"exported":true
  $ grep -o '"symbol":"App.Hidden.helper","kind":"function","name":"helper","in":"App.Hidden","file":"src/hidden.ml","line":1,"[a-z]*"' ir.jsonl
  "symbol":"App.Hidden.helper","kind":"function","name":"helper","in":"App.Hidden","file":"src/hidden.ml","line":1,"type"

A format string is one literal, as the source writes it.

  $ grep -o '"symbol":"Stdlib.Printf.printf"},{"kind":"lit","line":4,"name":"[^}]*}' ir.jsonl
  "symbol":"Stdlib.Printf.printf"},{"kind":"lit","line":4,"name":"\"%d\\n\""}

A name bound again is a second def. The last keeps the plain symbol, the one
other modules name, and a use of the first names the first.

  $ grep -o '"symbol":"App.Shadow.f[^"]*"' ir.jsonl
  "symbol":"App.Shadow.f/1"
  "symbol":"App.Shadow.f"
  "symbol":"App.Shadow.f/1"
