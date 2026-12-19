open! Import
module Claim = Doc_blocks.Claim

(* Checks and runs each stag block of learn_stag.md, printing what it gives, and
   any claim of its comments (see [Doc_blocks.Claim]) the output contradicts. *)

let document = "learn_stag.md"
let document_contents = lazy (In_channel.read_all ("../../../docs/" ^ document))

(* Each block is the file [doc.stag], whose lines are the document's. *)
let file = "doc.stag"

(* Deterministic limits only: a wall-clock limit fails whenever the machine is
   loaded, and fuel bounds a runaway evaluation as surely. *)
let limits =
  { Limits.fuel = Some 10_000_000; max_depth = Some 100_000; time_limit = None }
;;

module Transcript = struct
  type t =
    { signature : string list
    ; values : string list
    ; output : string
    ; errors : string
    ; warnings : string
    }

  let empty =
    { signature = []; values = []; output = ""; errors = ""; warnings = "" }
  ;;

  (* [...] in a claim stands for any text: its other pieces are in the text, in
     order. *)
  let holds t (claim : Claim.t) =
    let contains text pattern =
      let text = Doc_blocks.normalize text in
      Doc_blocks.normalize pattern
      |> String.Search_pattern.split_on (String.Search_pattern.create "...")
      |> List.map ~f:String.strip
      |> List.filter ~f:(Fn.non String.is_empty)
      |> List.fold_until
           ~init:0
           ~f:(fun pos piece ->
             match String.substr_index text ~pos ~pattern:piece with
             | Some i -> Continue (i + String.length piece)
             | None -> Stop false)
           ~finish:(fun _ -> true)
    in
    match claim with
    | Item item -> List.mem t.signature item ~equal:String.equal
    | Value { name; value } ->
      List.exists t.values ~f:(fun line ->
        let claimed = name ^ " = " ^ value in
        String.equal line claimed
        || String.is_suffix line ~suffix:("." ^ claimed))
    | Prints s -> contains t.output s
    | Error s -> contains t.errors s
    | Warning s -> contains t.warnings s
  ;;
end

let print_section name text =
  if not (String.is_empty (String.strip text))
  then
    printf
      "-- %s\n%s%s"
      name
      text
      (if String.is_suffix text ~suffix:"\n" then "" else "\n")
;;

let diagnostics_to_string ~contents diagnostics =
  let contents path = Option.some_if (String.equal path file) contents in
  List.map diagnostics ~f:(Diagnostic.to_string_hum ~contents) |> String.concat
;;

(* The value of each toplevel of [signature], in program order. *)
let values driver signature =
  let checked = Driver.checked driver in
  let idents =
    List.concat_map checked.program.sccs ~f:(fun scc -> scc.members)
    |> List.map ~f:(fun (member : Typed.Toplevel.t) ->
      Typed.Toplevel_ident.name member.ident, member.ident)
    |> Canonical_name.Map.of_alist_reduce ~f:(fun a _ -> a)
  in
  let rec walk modules (items : Signature.Item.t list) =
    List.concat_map items ~f:(function
      | Value { name; _ } ->
        let name =
          Canonical_name.create
            (Module_path.of_names Program (List.rev modules))
            name
        in
        (match Map.find idents name with
         | None -> []
         | Some ident ->
           (match
              Interpreter.find_toplevel (Driver.interpreter driver) ~ident
            with
            | Ok value ->
              [ Canonical_name.to_string name
                ^ " = "
                ^ Interpreter.Value.to_string_hum ~max_length:300 value
              ]
            | Error _ -> []))
      | Module { name; items = inner } -> walk (name :: modules) inner
      | Type _
      | Exception _
      | Module_alias _
      | Module_type _
      | Module_functor _
      | Functor _
      | Implicit_module _ -> [])
  in
  walk [] signature
;;

let failed_tests driver =
  Expect_test_runner.run ~limits driver
  |> List.filter ~f:(Fn.non Expect_test_runner.Test_result.passed)
  |> List.map ~f:(fun result ->
    Sexp.to_string_hum [%sexp (result : Expect_test_runner.Test_result.t)]
    ^ "\n")
  |> String.concat
;;

(* What each stale expansion should be. *)
let stale_expansions driver ~contents =
  List.filter_map (Inline_expansion.stale driver) ~f:(fun expansion ->
    Inline_expansion.edit expansion ~contents)
  |> List.map ~f:(fun (edit : Source_edit.t) ->
    "-- expansion:\n" ^ edit.replacement)
  |> String.concat
;;

let run_program (block : Doc_blocks.Block.t) =
  let output = Buffer.create 64 in
  let file = { Source_file.path = file; contents = block.code } in
  match
    Driver.check_files
      ~interpreter:Treewalk.interpreter
      ~limits
      ~output:(Buffer.add_string output)
      [ file ]
  with
  | Error errors ->
    { Transcript.empty with
      errors =
        diagnostics_to_string
          ~contents:block.code
          (List.map errors ~f:Diagnostic.of_driver_error)
    ; output = Buffer.contents output
    }
  | Ok driver ->
    let checked = Driver.checked driver in
    let signature =
      Signature.to_string_hum
        ~modes:block.modes
        ~crosses_access:checked.crosses_access
        checked.signature
    in
    let compile_time_output = Buffer.contents output in
    Buffer.clear output;
    let errors =
      match Driver.eval ~limits driver with
      | Ok () ->
        failed_tests driver
        ^ diagnostics_to_string
            ~contents:block.code
            (List.map
               (Inline_expansion.stale driver)
               ~f:Inline_expansion.diagnostic)
        ^ stale_expansions driver ~contents:block.code
      | Error error ->
        diagnostics_to_string
          ~contents:block.code
          [ Diagnostic.of_runtime_error error ]
    in
    print_string signature;
    print_section "compile-time output" compile_time_output;
    { signature = Doc_blocks.signature_items signature
    ; values = values driver checked.signature
    ; output = compile_time_output ^ Buffer.contents output
    ; errors
    ; warnings =
        diagnostics_to_string
          ~contents:block.code
          (List.map
             checked.warnings
             ~f:(Diagnostic.of_typecheck_error ~warning:true))
    }
;;

let rec remove path =
  if Sys_unix.is_directory_exn ~follow_symlinks:false path
  then (
    Array.iter (Sys_unix.readdir path) ~f:(fun name -> remove (path ^/ name));
    Core_unix.rmdir path)
  else Sys_unix.remove path
;;

let with_dir files ~f =
  let root = Filename_unix.temp_dir "learn_stag" "" in
  List.iter files ~f:(fun (path, contents) ->
    Core_unix.mkdir_p (Filename.dirname (root ^/ path));
    Out_channel.write_all (root ^/ path) ~data:contents);
  Exn.protect ~f:(fun () -> f root) ~finally:(fun () -> remove root)
;;

(* Checks each target, running executables and the expect tests of the others. *)
let run_project (block : Doc_blocks.Block.t) =
  let files = ("stag-project", "") :: Doc_blocks.project_files block.code in
  with_dir files ~f:(fun root ->
    let print_diagnostics diagnostics =
      let contents path = List.Assoc.find files path ~equal:String.equal in
      List.map diagnostics ~f:(Diagnostic.to_string_hum ~contents)
      |> String.concat
    in
    match Stag_build.Project.load ~root () with
    | Error diagnostics ->
      { Transcript.empty with errors = print_diagnostics diagnostics }
    | Ok project ->
      List.fold
        (Stag_build.Project.targets project)
        ~init:Transcript.empty
        ~f:(fun (t : Transcript.t) target ->
          let output = Buffer.create 64 in
          printf "-- target %s\n" (Stag_build.Project.Target.name target);
          match
            Stag_build.Program.check
              ~output:(Buffer.add_string output)
              ~limits
              project
              target
            |> Result.map_error ~f:List.return
            |> Result.bind ~f:(fun (_, checked) ->
              Stag_build.Pipeline.Checked.to_result checked)
          with
          | Error diagnostics ->
            { t with errors = t.errors ^ print_diagnostics diagnostics }
          | Ok driver ->
            let signature =
              Signature.to_string_hum (Driver.checked driver).signature
            in
            print_string signature;
            let errors =
              match target.stanza.kind with
              | Executable ->
                (match Driver.eval ~limits driver with
                 | Ok () -> ""
                 | Error error ->
                   print_diagnostics [ Diagnostic.of_runtime_error error ])
              | Library | Test -> failed_tests driver
            in
            { signature = t.signature @ Doc_blocks.signature_items signature
            ; values = t.values
            ; output = t.output ^ Buffer.contents output
            ; errors = t.errors ^ errors
            ; warnings = t.warnings
            }))
;;

let run (block : Doc_blocks.Block.t) =
  printf "=== %s:%d\n" document block.line;
  let transcript =
    match block.kind with
    | Program | Error -> run_program block
    | Project -> run_project block
  in
  List.iter transcript.values ~f:print_endline;
  print_section "output" transcript.output;
  print_section "warnings" transcript.warnings;
  (match block.kind, String.is_empty transcript.errors with
   | Error, true -> print_endline "!! EXPECTED AN ERROR"
   | (Program | Project), false -> print_endline "!! UNEXPECTED ERROR"
   | _ -> ());
  print_string transcript.errors;
  let claims = Doc_blocks.claims block.code in
  (match block.kind with
   | Error
     when not
            (List.exists claims ~f:(function
              | Error _ -> true
              | Item _ | Value _ | Prints _ | Warning _ -> false)) ->
     print_endline "!! AN ERROR BLOCK MUST CLAIM ITS ERROR"
   | _ -> ());
  List.iter claims ~f:(fun claim ->
    if not (Transcript.holds transcript claim)
    then print_s [%message "!! CLAIM DOES NOT HOLD" (claim : Claim.t)])
;;

let%expect_test "learn_stag.md" =
  List.iter (Doc_blocks.parse (force document_contents)) ~f:run;
  [%expect
    {|
    === learn_stag.md:30
    module Doc : sig
      val answer : int
      val million : int
      val negative : int
      val greeting : string
      val raw : string
      val letter : char
      val yes : bool
      val nothing : unit
      val sum : int
      val diff : int
      val quotient : int
      val smaller : bool
      val joined : string
      val shown : string
      val flipped : bool
      val add : int -> int -> int
      val add5 : int -> int
      val eight : int
      val twice : ('a -> 'a) -> 'a -> 'a
      val square : int -> int
      val sixteen : int
      val shout : string -> string
      val size : array['a] -> int
      val fact : int -> int
      val fact10 : int
      val word : string
      val word_length : int
      val is_even : int -> bool
      val is_odd : int -> bool
      val even10 : bool
      val hello : unit
    end
    Doc.answer = 42
    Doc.million = 1000000
    Doc.negative = -7
    Doc.greeting = "hello\tworld\n"
    Doc.raw = "no \\escapes here"
    Doc.letter = 'x'
    Doc.yes = true
    Doc.nothing = ()
    Doc.sum = 3
    Doc.diff = 13
    Doc.quotient = 3
    Doc.smaller = true
    Doc.joined = "foobar"
    Doc.shown = "42"
    Doc.flipped = false
    Doc.add = <fun>
    Doc.add5 = <fun>
    Doc.eight = 8
    Doc.twice = <fun>
    Doc.square = <fun>
    Doc.sixteen = 16
    Doc.shout = <fun>
    Doc.size = <fun>
    Doc.fact = <fun>
    Doc.fact10 = 3628800
    Doc.word = "hello"
    Doc.word_length = 5
    Doc.is_even = <fun>
    Doc.is_odd = <fun>
    Doc.even10 = true
    Doc.hello = ()
    -- output
    hello, stag
    === learn_stag.md:94
    module Doc : sig
      type point = { x : int; y : int }
      val origin : point
      val moved : point
      val y : int
      val pair : int * string
      type shape = Circle of int | Rect of int * int | Empty
      val shapes : shape * shape * shape
      type tree['a] = Leaf | Node of 'a * ptr[tree['a]] * ptr[tree['a]]
      val tag : [`Num of int; ..'a]
      val person : {`age : int; `name : string}
      val older : {`age : int; `name : string}
      val with_id : {`age : int; `id : int; `name : string}
      val without_age : {`name : string}
      val get_name : {`name : 'a; ..'b} -> 'a
    end
    Doc.origin = {Doc.x = 0; y = 0}
    Doc.moved = {Doc.x = 0; y = 5}
    Doc.y = 5
    Doc.pair = (1, "one")
    Doc.shapes = (Doc.Circle 2, Doc.Rect (3, 4), Doc.Empty)
    Doc.tag = `Num 7
    Doc.person = {`age = 36; `name = "ada"}
    Doc.older = {`age = 37; `name = "ada"}
    Doc.with_id = {`age = 36; `id = 1; `name = "ada"}
    Doc.without_age = {`name = "ada"}
    Doc.get_name = <fun>
    === learn_stag.md:124
    module Doc : sig
      type shape = Circle of int | Rect of int * int | Empty
      val area : shape -> int
      val areas : int * int
      val describe : int * string -> string
      val d : string
      val size : [`Nothing | `Num of int | `Str of string] -> int
      val name_of : {`name : 'a; ..'b} -> 'a
      exception Not_found of string
      val lookup : string -> int
      val safe : string -> int
      val found : int * int
      val corners : shape -> int
      val c : int
      val small : int -> bool
      val s : bool * bool
      val either : [`L of 'a | `R of 'a] -> 'a
    end
    Doc.area = <fun>
    Doc.areas = (12, 12)
    Doc.describe = <fun>
    Doc.d = "one, spelled out"
    Doc.size = <fun>
    Doc.name_of = <fun>
    Doc.lookup = <fun>
    Doc.safe = <fun>
    Doc.found = (1, -1)
    Doc.corners = <fun>
    Doc.c = 3
    Doc.small = <fun>
    Doc.s = (true, false)
    Doc.either = <fun>
    === learn_stag.md:177
    File "doc.stag", line 179, characters 10-55:
    179 | let f s = match s with Circle _ -> 0 | Rect (0, _) -> 1
                    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: This match is not exhaustive [non-exhaustive]: it does not cover `Empty`
    === learn_stag.md:183
    module Doc : sig
      val g : int -> string
      val h : int -> string
      val partial : int -> string
    end
    Doc.g = <fun>
    Doc.h = <fun>
    Doc.partial = <fun>
    -- warnings
    File "doc.stag", line 184, characters 52-53:
    184 | let g n = match n with 0 -> "zero" | _ -> "other" | 1 -> "one"
                                                              ^
    Warning: This case is unused [unused-arm]: the cases before it match every value it does
    File "doc.stag", line 192, characters 16-40:
    192 | let partial n = match n with 0 -> "zero"
                          ^^^^^^^^^^^^^^^^^^^^^^^^
    Warning: This match is not exhaustive [non-exhaustive]: it does not cover `1`
    === learn_stag.md:198
    File "doc.stag", line 199, characters 23-29:
    199 | let g s = match s with Circle r | Empty -> 0 | Rect _ -> 1
                                 ^^^^^^
    Error: Unbound constructor Circle
    File "doc.stag", line 199, characters 30-31:
    199 | let g s = match s with Circle r | Empty -> 0 | Rect _ -> 1
                                        ^
    Error: The variable r is bound by only one side of this or-pattern, but both sides must bind the same variables
    File "doc.stag", line 199, characters 34-39:
    199 | let g s = match s with Circle r | Empty -> 0 | Rect _ -> 1
                                            ^^^^^
    Error: Unbound constructor Empty
    === learn_stag.md:211
    module Doc : sig
      val p : ptr[int]
      val one : int
      val stored : int
      type point = { x : int; y : int }
      val q : ptr[point]
      val copy : point
      val after : point * point
      type tree = Leaf of int | Branch of ptr[tree * tree]
      val rec_sum : tree -> int
      val tree : tree
      val total : int
    end
    Doc.p = Ptr.make 2
    Doc.one = 1
    Doc.stored = 2
    Doc.q = Ptr.make {Doc.x = 10; y = 2}
    Doc.copy = {Doc.x = 1; y = 2}
    Doc.after = ({Doc.x = 10; y = 2}, {Doc.x = 1; y = 2})
    Doc.rec_sum = <fun>
    Doc.tree = Doc.Branch (Ptr.make (Doc.Leaf 1, Doc.Branch (Ptr.make (Doc.Leaf 2, Doc.Leaf 3))))
    Doc.total = 6
    === learn_stag.md:234
    File "doc.stag", line 235, characters 5-8:
    235 | type bad = Bad of int * bad        (* Error: recursive *)
               ^^^
    Error: The type Doc.bad contains itself by value; break the cycle with ptr
    === learn_stag.md:238
    module Doc : sig
      val b : box[int * int]
      val pair : int * int
      val first : box[int * int] -> int
    end
    Doc.b = Box.make (1, 2)
    Doc.pair = (1, 2)
    Doc.first = <fun>
    === learn_stag.md:245
    File "doc.stag", line 247, characters 21-29:
    247 | let bad (u : unit) = b.* <- 2
                               ^^^^^^^^
    Error: A box is immutable: only a pointer ([ptr]) can be stored to
    === learn_stag.md:255
    module Doc : sig
      val count_to : int -> int
      val c : int
      val mut counter : int
      val tick : 'a -> unit
      val ticked : int
    end
    Doc.count_to = <fun>
    Doc.c = 6
    Doc.counter = 2
    Doc.tick = <fun>
    Doc.ticked = 2
    === learn_stag.md:270
    File "doc.stag", line 272, characters 10-16:
    272 | let f u = x <- 2                   (* Error: x is not mutable *)
                    ^^^^^^
    Error: The variable x is not mutable: only one bound by [let mut] can be assigned to
    === learn_stag.md:283
    module Doc : sig
      type point = { x : int; y : int }
      type seg = { a : point; b : point }
      val bump_x : 'a -> int
      val bumped : int
      val peek : 'a -> int
      val peeked : int
      val off_by : offset[seg, int]
      val read_by : seg -> int
      val seg_y : int
      val set_by : 'a -> int
      val updated_y : int
    end
    Doc.bump_x = <fun>
    Doc.bumped = 10
    Doc.peek = <fun>
    Doc.peeked = 4
    Doc.off_by = <offset>
    Doc.read_by = <fun>
    Doc.seg_y = 9
    Doc.set_by = <fun>
    Doc.updated_y = 99
    === learn_stag.md:316
    File "doc.stag", line 320, characters 2-5:
    320 |   p.* <- 2
            ^^^
    Error: This is read_only, because x is not mutable (at doc.stag:319:10-12), then it is the address of x (at doc.stag:319:10-12), then p is used (at doc.stag:320:2-3), then it is read from a pointer's cell, which may hold it (at doc.stag:320:2-5), then it is dereferenced (at doc.stag:320:2-5), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at doc.stag:320:2-5)
    === learn_stag.md:330
    module Doc : sig
      val xs : array[int]
      val len : int
      val after : int * int
      val doubled : array[int]
      val first_or_zero : array[int] -> int
      val f0 : int
    end
    Doc.xs = [| 10; 25; 30; 40 |]
    Doc.len = 3
    Doc.after = (25, 4)
    Doc.doubled = [| 2; 4; 6 |]
    Doc.first_or_zero = <fun>
    Doc.f0 = 2
    === learn_stag.md:349
    module Doc : sig
      val xs : list[int]
      val rec_len : list['a] -> int
      val first : list['a] -> option['a]
      val hd : option[int]
      val doubled : list[int]
      val total : int
      val evens : list[int]
      val found : option[int]
      val default : int
      val parsed : option[int]
      val res : result[int, '_a]
      val words : string
      val sexp : string
    end
    Doc.xs = Cons (Box.make (1, Cons (Box.make (2, Cons (Box.make (3, Nil))))))
    Doc.rec_len = <fun>
    Doc.first = <fun>
    Doc.hd = Some 1
    Doc.doubled = Cons (Box.make (2, Cons (Box.make (4, Cons (Box.make (6, Nil))))))
    Doc.total = 6
    Doc.evens = Cons (Box.make (2, Cons (Box.make (4, Nil))))
    Doc.found = None
    Doc.default = 0
    Doc.parsed = Some 12
    Doc.res = Ok 2
    Doc.words = "a, b"
    Doc.sexp = "(a\"b c\")"
    === learn_stag.md:370
    module Doc : sig
      module Geometry : sig
        type point = { x : int; y : int }
        val origin : point
        module Inner : sig
          val unit_x : point
        end
      end
      val o : Geometry.point
      val ux : int
      val get_x : Geometry.point -> int
      val x : int
      val shadowed : int
      val prim : int
    end
    Doc.Geometry.origin = {Doc.Geometry.x = 0; y = 0}
    Doc.Geometry.Inner.unit_x = {Doc.Geometry.x = 1; y = 0}
    Doc.o = {Doc.Geometry.x = 0; y = 0}
    Doc.ux = 1
    Doc.get_x = <fun>
    Doc.x = 10
    Doc.shadowed = 10
    Doc.prim = 3
    === learn_stag.md:407
    module Doc : sig
      module type Counter = sig
        type t
        val make : int -> t
        val inc : t -> int
      end
      module Counter : sig
        type t
        val make : int -> t
        val inc : t -> int
      end
      val c : Counter.t
      val first_two : int * int
    end
    Doc.Counter.make = <fun>
    Doc.Counter.inc = <fun>
    Doc.c = Ptr.make 2
    Doc.first_two = (1, 2)
    === learn_stag.md:432
    -- target main
    module Math : sig
      module Arith : sig
        val square : int -> int
      end
    end
    module Ffi : sig
      module C : sig
        val labs : int -> int
      end
    end
    module Main : sig
      val main : unit
      val at_compile_time : string
      val print_it : unit
    end
    -- target ffi
    module Ffi : sig
      module C : sig
        val labs : int -> int
      end
    end
    -- target math
    module Math : sig
      module Arith : sig
        val square : int -> int
      end
    end
    -- output
    49
    three
    === learn_stag.md:464
    module Doc : sig
      module type ORD = sig
        type t
        val compare : t -> t -> int
      end
      module Max (O : sig
        type t
        val compare : t -> t -> int
      end) : sig
        type t = O.t
        val max : O.t -> O.t -> O.t
      end
      module Int_ord : sig
        type t = int
        val compare : int -> int -> int
      end
      module M = Max(Int_ord)
      val m : Int_ord.t
      val n : int
      module Pick (A : sig
        type t
        val compare : t -> t -> int
      end) (B : sig
        type t
        val compare : t -> t -> int
      end) : sig
        val first : A.t -> B.t -> A.t
      end
      module Also (O : sig
        type t
        val compare : t -> t -> int
      end) : sig
        val same : O.t -> int
      end
    end
    Doc.Int_ord.compare = <fun>
    Doc.m = 9
    Doc.n = 2
    === learn_stag.md:506
    module Doc : sig
      module type ORD = sig
        type t
        val compare : t -> t -> int
      end
      module Int_ord : sig
        type t = int
        val compare : int -> int -> int
      end
      module Sets : sig
        module Make (O : sig
          type t
          val compare : t -> t -> int
        end) : sig
          type t
          val empty : t
        end
      end
      module S = Sets.Make(Int_ord)
      val e : S.t
    end
    Doc.Int_ord.compare = <fun>
    Doc.e = Nil
    === learn_stag.md:538
    module Doc : sig
      module type Source = sig
        type t : unsized
        val mut state : t
        val step : ptr[t] @ local -> int
      end
      val make_counter : int -> (module Source)
      val make_fib : 'a -> (module Source)
      val next : (module Source) -> int
      val results : int * int * int * int * int
    end
    Doc.make_counter = <fun>
    Doc.make_fib = <fun>
    Doc.next = <fun>
    Doc.results = (10, 11, 0, 1, 1)
    === learn_stag.md:583
    module Doc : sig
      module type Printable = sig
        type t
        val render : t -> string
      end
      implicit module Int_printable : Printable with type t = int
      implicit module Pair_printable {A : Printable} {B : Printable} : Printable with type t = A.t * B.t
      val render : {P : Printable} -> P.t -> string
      val rendered : string
      val hex_like : string
    end
    Doc.rendered = "(1, 2)"
    Doc.hex_like = "(#3, #4)"
    === learn_stag.md:628
    module Doc : sig
      val a : array[int]
      val b : array[int]
      val isolated : int * int
      val pair : Owned.t[int] * Shared.t[int]
      val pair2 : Owned.t[int] * Shared.t[int]
      val ownership : int * int
      type bag = { items : array[int]; tag : string }
      implicit module Copy_bag : Copy with type t = bag
      implicit module Sexp_bag : Core.Sexp.Sexp with type t = bag
      val sexp_of_bag : bag -> Core.Sexp.sexp
      val bag_of_sexp_exn : Core.Sexp.sexp -> bag
      val bag_of_sexp : Core.Sexp.sexp -> result[bag, Core.Sexp.Of_sexp_error.t]
      val orig : bag
      val cloned : bag
      val bag_ok : int * int * string
      val dup_record : {`id : int; ..'a} -> {`id : int; ..'a} * {`id : int; ..'a} with ..'a : Copy
    end
    Doc.a = [| 1; 2; 3 |]
    Doc.b = [| 99; 2; 3 |]
    Doc.isolated = (1, 99)
    Doc.pair = ({Owned.ptr = Ptr.make 10}, {Shared.ptr = Ptr.make 22})
    Doc.pair2 = ({Owned.ptr = Ptr.make 11}, {Shared.ptr = Ptr.make 22})
    Doc.ownership = (10, 22)
    Doc.sexp_of_bag = <fun>
    Doc.bag_of_sexp_exn = <fun>
    Doc.bag_of_sexp = <fun>
    Doc.orig = {Doc.items = [| 1; 2 |]; tag = "a"}
    Doc.cloned = {Doc.items = [| 7; 2 |]; tag = "a"}
    Doc.bag_ok = (1, 7, "((items(1 2))(tag a))")
    === learn_stag.md:664
    File "doc.stag", line 667, characters 10-14:
    667 | let bad = copy p
                    ^^^^
    Error: No implicit `Copy` for ptr[int]: raw `ptr[...]` has no automatic `Copy` (use `Shared.t`, `Owned.t`, `{Ptr.Shallow.Copy}`, or `{Ptr.Deep.Copy}`)
    === learn_stag.md:681
    module Doc : sig
      val count : int -> (unit =[int]=> string)[<coroutine at doc.stag:682:25-688:8>]
      val drain : ptr[(unit =[int]=> string)['a]] @ local -> int
      val total : int
    end
    Doc.count = <fun>
    Doc.drain = <fun>
    Doc.total = 6
    -- output
    done
    === learn_stag.md:710
    module Doc : sig
      val summer : (int =[int]=> int)[<coroutine at doc.stag:711:13-718:12>]
      val fed : int
    end
    Doc.summer = <coroutine>
    Doc.fed = 6
    === learn_stag.md:743
    module Doc : sig
      val pair : (unit =[int]=> int)[<coroutine at doc.stag:744:11-48>]
      val both : (unit =[int]=> int)[<coroutine at doc.stag:746:11-749:13>]
      val firsts : int * int * int
      val counter : int
    end
    Doc.pair = <coroutine>
    Doc.both = <coroutine>
    Doc.firsts = (1, 2, 2)
    Doc.counter = 7
    === learn_stag.md:775
    module Doc : sig
      module Gen : sig
        val count : int -> (unit =[int]=> unit)[<frame 0 of Doc.Gen.count : Copy>]
      end
      val forked : int
    end
    Doc.Gen.count = <fun>
    Doc.forked = 0
    === learn_stag.md:806
    module Doc : sig
      type fuse['a, 'b] = { a : 'a; b : 'b; in_second : bool }
      implicit module Fuse ['a, 'b] {A : Coroutine with type t = 'a} {B : Coroutine with type t = 'b with type arg = A.arg with type yield = A.yield} : Coroutine with type t = fuse['a, 'b] with type arg = A.arg with type yield = A.yield with type ret = B.ret
      val one : (unit =[int]=> string)[<coroutine at doc.stag:834:10-42>]
      val two : (unit =[int]=> string)[<coroutine at doc.stag:835:10-42>]
      val fused : int * int * string
    end
    Doc.one = <coroutine>
    Doc.two = <coroutine>
    Doc.fused = (1, 2, "two")
    === learn_stag.md:851
    module Doc : sig
      module type Dyn_co = sig
        type k : unsized
        val mut co : (unit =[int]=> int)[k]
        val frame_bytes : int
      end
      val size_behind : ptr['a] @ local -> int
      val dyn : int -> (module Dyn_co)
      val run_dyn : (module Dyn_co) -> int
      val dyn_total : int
    end
    Doc.size_behind = <fun>
    Doc.dyn = <fun>
    Doc.run_dyn = <fun>
    Doc.dyn_total = 45
    === learn_stag.md:880
    module Doc : sig
      val one : <int>{..'a}
      val plus_x : <int>{x : int; ..'a}
      val two : <int>{..'a}
      val three : int
      val loud : int
      val f : int -> int
      val f2 : int
      val g : int -> int
      val g2 : int
      val power : int -> <int>{..'a} -> <int>{..'b} where ..'a <= {..'b}
      val cube : int -> int
      val c : int
      val square : int -> int
      val run_cube : int -> int
      val twenty_seven : int
    end
    -- compile-time output
    compiling
    Doc.one = <code>
    Doc.plus_x = <code>
    Doc.two = <code>
    Doc.three = 3
    Doc.loud = 0
    Doc.f = <fun>
    Doc.f2 = 2
    Doc.g = <fun>
    Doc.g2 = 21
    Doc.power = <fun>
    Doc.cube = <fun>
    Doc.c = 27
    Doc.square = <fun>
    Doc.run_cube = <fun>
    Doc.twenty_seven = 27
    -- output
    compiling
    === learn_stag.md:928
    module Doc : sig
      val n : int
      val uses_n : <int>{..'a}
      val local_const : <string>{..'a}
      val local_int : <int>{..'_a}
      val computed : <'_a>{k : '_a; ..'_b}
      val argument : 'a -> <'b>{x : 'b; ..'c}
      val lift : 'a @ portable -> <'a>{..'b}
      val lifted : int
      val incr : <unit>{x : mut int; ..'a}
      val twice_incr : 'a -> int
      val two : int
    end
    Doc.n = 3
    Doc.uses_n = <code>
    Doc.local_const = <code>
    Doc.local_int = <code>
    Doc.computed = <code>
    Doc.argument = <fun>
    Doc.lift = <fun>
    Doc.lifted = 5
    Doc.incr = <code>
    Doc.twice_incr = <fun>
    Doc.two = 2
    === learn_stag.md:960
    File "doc.stag", line 961, characters 20-21:
    961 | let argument x = .< x >.
                              ^
    Error: The quote can't embed x, as it may not be portable. Bind it as (x @ portable) to embed it, or write [forget x in ...] to make x a free variable of the quote
    === learn_stag.md:967
    File "doc.stag", line 968, characters 52-53:
    968 | let shadowed x = let y = 1 in forget y in Int.add x y
                                                              ^
    Error: y is not in scope here: it was forgotten by [forget y in ...]
    === learn_stag.md:975
    File "doc.stag", line 977, characters 31-38:
    977 | let at_compile_time = .~(match counter with 0 -> .< "zero" >. | _ -> .< "more" >.)
                                         ^^^^^^^
    Error: The mutable toplevel Doc.counter is used at compile time: mutable toplevels exist only at runtime
    === learn_stag.md:987
    module Doc : sig
      type color = Red | Green | Blue of int
      val t : Stag.Type.t[color]
      implicit module Sexp_color : Core.Sexp.Sexp with type t = color
      val sexp_of_color : color -> Core.Sexp.sexp
      val color_of_sexp_exn : Core.Sexp.sexp -> color
      val color_of_sexp : Core.Sexp.sexp -> result[color, Core.Sexp.Of_sexp_error.t]
      val s : string
      val back : result[color, Core.Sexp.Of_sexp_error.t]
      val constructors : Stag.Type.t['a] -> int with 'a : unsized
      val n_colors : int
      val make_answer : int -> list[Stag.Toplevel.t]
      module Answer : sig
        val answer : int
      end
      val answer : int
    end
    Doc.t = <type>
    Doc.sexp_of_color = <fun>
    Doc.color_of_sexp_exn = <fun>
    Doc.color_of_sexp = <fun>
    Doc.s = "(Blue 3)"
    Doc.back = Ok Doc.Red
    Doc.constructors = <fun>
    Doc.n_colors = 3
    Doc.make_answer = <fun>
    Doc.Answer.answer = 42
    Doc.answer = 42
    === learn_stag.md:1022
    module Doc : sig
      type fruit = Apple | Pear
      implicit module Sexp_fruit : Core.Sexp.Sexp with type t = fruit
      val sexp_of_fruit : fruit -> Core.Sexp.sexp
      val fruit_of_sexp_exn : Core.Sexp.sexp -> fruit
      val fruit_of_sexp : Core.Sexp.sexp -> result[fruit, Core.Sexp.Of_sexp_error.t]
      val apple_sexp : string
      val with_alias : string -> Stag.Toplevel.t -> list[Stag.Toplevel.t]
      val base_n : int
      val base_n_copy : int
      val copied : int
      val dup_block : list[Stag.Toplevel.t] -> list[Stag.Toplevel.t]
      val a : int
      val a_v2 : int
      val b : int
      val b_v2 : int
      val sum_v2 : int
      val make_val : string -> list[Stag.Module_type.Item.t]
      module S : sig
        val x : int
        val y : int
        val label : string
      end
      val const_sum : int
      val portable_label : string
      module Wrapped : sig
        val k : int
        val k_v2 : int
      end
      val k2 : int
      val bind_opt : Stag.Expr.t -> Stag.Expr.t
      val add_opts : option[int] -> option[int] -> option[int]
      val added : option[int]
      val missing : option[int]
    end
    Doc.sexp_of_fruit = <fun>
    Doc.fruit_of_sexp_exn = <fun>
    Doc.fruit_of_sexp = <fun>
    Doc.apple_sexp = "Apple"
    Doc.with_alias = <fun>
    Doc.base_n = 7
    Doc.base_n_copy = 7
    Doc.copied = 7
    Doc.dup_block = <fun>
    Doc.a = 10
    Doc.a_v2 = 10
    Doc.b = 20
    Doc.b_v2 = 20
    Doc.sum_v2 = 30
    Doc.make_val = <fun>
    Doc.S.x = 1
    Doc.S.y = 2
    Doc.S.label = "ok"
    Doc.const_sum = 3
    Doc.portable_label = "ok"
    Doc.Wrapped.k = 5
    Doc.Wrapped.k_v2 = 5
    Doc.k2 = 5
    Doc.bind_opt = <fun>
    Doc.add_opts = <fun>
    Doc.added = Some 5
    Doc.missing = None
    === learn_stag.md:1116
    module Doc : sig
      val sum_pair : ptr[int * int] @ local read_only -> int
      val ro_sum : int
    end
    Doc.sum_pair = <fun>
    Doc.ro_sum = 9
    === learn_stag.md:1123
    File "doc.stag", line 1124, characters 43-46:
    1124 | let try_write (p : ptr[int] @ read_only) = p.* <- 1
                                                      ^^^
    Error: This is read_only, because it is annotated read_only (at doc.stag:1124:30-39), then p is passed to the function (at doc.stag:1124:43-51), then p is used (at doc.stag:1124:43-44), then it is read from a pointer's cell, which may hold it (at doc.stag:1124:43-46), then it is dereferenced (at doc.stag:1124:43-46), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at doc.stag:1124:43-46)
    === learn_stag.md:1128
    module Doc : sig
      val sum3 : int -> int -> int -> int
      val s : int
      val read_local : ptr[int] @ local -> int
      val sign : ptr[int] @ local -> (ptr[int] @ regional -> int) -> int
      val keep : 'a -> 'a with 'a : pointer_free
      val kept : int @ local -> int
      val make_local : 'a -> ptr['a] @ local
      val used : int
      val second : 'a -> ptr['a]
    end
    Doc.sum3 = <fun>
    Doc.s = 7
    Doc.read_local = <fun>
    Doc.sign = <fun>
    Doc.keep = <fun>
    Doc.kept = <fun>
    Doc.make_local = <fun>
    Doc.used = 5
    Doc.second = <fun>
    === learn_stag.md:1167
    File "doc.stag", line 1169, characters 13-32:
    1169 | let leak x = stack_ (Ptr.make x)
                        ^^^^^^^^^^^^^^^^^^^
    Error: This is local, because it is allocated by [stack_] (at doc.stag:1169:13-32), then it is part of the value (at doc.stag:1169:13-32), but must be at most regional, because the function returns it, ending its region (return it with [exclave_] instead) (at doc.stag:1169:13-32)
    === learn_stag.md:1181
    File "doc.stag", line 1185, characters 8-12:
    1185 | let s = keep "s"
                   ^^^^
    Error: This type has pointers, because its type turned out to be string, which has pointers (at doc.stag:1185:13-16), but must be pointer-free, because it is annotated 'a : pointer_free (at doc.stag:1184:11-56)
    === learn_stag.md:1189
    File "doc.stag", line 1193, characters 41-44:
    1193 | let f x = let p = stack_ (Ptr.make x) in g p
                                                    ^^^
    Error: This is local, because it is allocated by [stack_] (at doc.stag:1193:18-37), then it is part of the value (at doc.stag:1193:18-37), then p is used (at doc.stag:1193:43-44), but must be at most regional, because it is passed in a tail call, after the current region has ended (mark the call [@nontail]) (at doc.stag:1193:43-44)
    === learn_stag.md:1197
    module Doc : sig
      val g : ptr[int] @ local -> int
      val f : int -> int
      val seven : int
    end
    Doc.g = <fun>
    Doc.f = <fun>
    Doc.seven = 7
    === learn_stag.md:1208
    File "doc.stag", line 1210, characters 21-36:
    1210 | let wrap (x : int) = Box.make (lb x)
                                ^^^^^^^^^^^^^^^
    Error: This is local, because it is allocated by [stack_] (at doc.stag:1209:28-47), then it is part of the value (at doc.stag:1209:28-47), then the function returns it (at doc.stag:1209:19-47), then the function returns it (at doc.stag:1210:30-36), then it is passed to a function (at doc.stag:1210:21-36), then Box.make holds it, then the function returns it (at doc.stag:1210:21-36), but must be at most regional, because the function returns it, ending its region (return it with [exclave_] instead) (at doc.stag:1210:21-36)
    === learn_stag.md:1215
    module Doc : sig
      val lb : int -> box[int] @ local
      val wrap : int -> box[box[int]] @ local
    end
    Doc.lb = <fun>
    Doc.wrap = <fun>
    === learn_stag.md:1229
    module Doc : sig
      val mk : int @ _ -> box[int] @ 'm0 with gc <= 'm0
      val unbox : box[int] @ _ -> int @ _
      val kept : box[int]
      val temp : unit @ _ -> int @ _
    end
    Doc.mk = <fun>
    Doc.unbox = <fun>
    Doc.kept = Box.make 1
    Doc.temp = <fun>
    === learn_stag.md:1241
    module Doc : sig
      val mk : int -> box[int]
      val unbox : box[int] -> int
      val total : int
    end
    Doc.mk = <fun>
    Doc.unbox = <fun>
    Doc.total = 3
    === learn_stag.md:1248
    File "doc.stag", line 1250, characters 23-58:
    1250 | let leaks (u : unit) = region_ (let b @ local = mk 1 in b)
                                  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: This is local, because it is annotated local (at doc.stag:1250:40-45), then b is used (at doc.stag:1250:56-57), then the [region_] returns it (at doc.stag:1250:31-58), then the [region_] gives it (at doc.stag:1250:23-58), but must be at most regional, because the function returns it, ending its region (return it with [exclave_] instead) (at doc.stag:1250:23-58)
    File "doc.stag", line 1250, characters 31-58:
    1250 | let leaks (u : unit) = region_ (let b @ local = mk 1 in b)
                                          ^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: This is local, because it is annotated local (at doc.stag:1250:40-45), then b is used (at doc.stag:1250:56-57), but must be at most regional, because the [region_] returns it, ending its region (return it with [exclave_] instead) (at doc.stag:1250:31-58)
    === learn_stag.md:1262
    module Doc : sig
      val embed : 'a @ portable -> <'a>{..'b}
      val first : int * int @ local -> int
      val len : string @ local -> int
      val sum : int
      val same : string -> string
      val first_len : (string @ local -> int) -> string -> int
      val capped : 'a @ portable -> 'a @ portable
      val ok : int
    end
    Doc.embed = <fun>
    Doc.first = <fun>
    Doc.len = <fun>
    Doc.sum = 3
    Doc.same = <fun>
    Doc.first_len = <fun>
    Doc.capped = <fun>
    Doc.ok = 1
    === learn_stag.md:1292
    File "doc.stag", line 1294, characters 22-42:
    1294 | let use (x @ local) = apply (fun y -> 0) x
                                 ^^^^^^^^^^^^^^^^^^^^
    Error: This is regional, because it is annotated local (at doc.stag:1294:13-18), then x is passed to the function (at doc.stag:1294:22-42), then x is used (at doc.stag:1294:41-42), then its type turned out to be string, which has pointers, then it is passed to a function (at doc.stag:1294:22-42), but must be at most global, because its type is written without a mode (at doc.stag:1293:15-21), then it is passed to a function (at doc.stag:1293:34-37), then x is used (at doc.stag:1293:36-37), then x is passed to the function (at doc.stag:1293:34-37)
    === learn_stag.md:1298
    module Doc : sig
      val apply : (string -> int) -> string -> int
      val use : string @ local -> int
    end
    Doc.apply = <fun>
    Doc.use = <fun>
    === learn_stag.md:1303
    File "doc.stag", line 1305, characters 10-34:
    1305 | let bad = capped (Int.to_string 3)
                     ^^^^^^^^^^^^^^^^^^^^^^^^
    Error: This is nonportable, because a function type fixes it, as a function is used at a type with other modes, then the function returns it (at doc.stag:1305:17-34), then it is passed to a function (at doc.stag:1305:10-34), but must be at most portable, because it is annotated 'n <= portable (at doc.stag:1304:37-51), then the function returns it (at doc.stag:1304:63-64), then x is used (at doc.stag:1304:63-64), then x is passed to the function (at doc.stag:1304:54-64)
    === learn_stag.md:1309
    File "doc.stag", line 1316, characters 20-25:
    1316 | let bad = cell.* <- exact
                               ^^^^^
    Error: This is external, because it is annotated external (at doc.stag:1313:12-20), then Doc.exact is used (at doc.stag:1316:20-25), then it is stored into a cell, which holds only what fits its modality (at doc.stag:1316:20-25), but must be at most gc, because Doc.cell is not generalized, so what its cells hold is fixed by its definition (nonportable gc by default)
    === learn_stag.md:1320
    File "doc.stag", line 1322, characters 34-60:
    1322 | let store (p : ptr[ptr[int]]) x = p.* <- stack_ (Ptr.make x)
                                             ^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: This is local, because it is allocated by [stack_] (at doc.stag:1322:41-60), then it is part of the value (at doc.stag:1322:41-60), but must be at most global, because it is stored through a pointer, which may outlive any region (at doc.stag:1322:41-60)
    === learn_stag.md:1333
    module Doc : sig
      type boxed = { inner : ptr[int] @@ global; other : ptr[int] }
      val get_inner : boxed @ local -> ptr[int]
      val cell : ptr[string @@ external]
      val put : string @ external -> unit
    end
    Doc.get_inner = <fun>
    Doc.cell = Ptr.make "s"
    Doc.put = <fun>
    === learn_stag.md:1343
    File "doc.stag", line 1345, characters 35-36:
    1345 | let put (s @ external) = cell.* <- s
                                              ^
    Error: This is external, because it is annotated external (at doc.stag:1345:13-21), then s is passed to the function (at doc.stag:1345:25-36), then s is used (at doc.stag:1345:35-36), then its type turned out to be string, which has pointers, then it is stored into a cell, which holds only what fits its modality (at doc.stag:1345:35-36), but must be at most gc, because Doc.cell is not generalized, so what its cells hold is fixed by its definition (nonportable gc by default)
    === learn_stag.md:1352
    module Doc : sig
      type cell['a, 'm0 : mode] = { value : 'a @@ 'm0 }
      val gc_cell : cell[string, gc]
      val read_cell : cell['a, 'm0] -> 'a
      type sorter['a, 'm0 : mode] = { cmp : 'a @ 'm0 -> ('a @ 'm0 -> int) @ 'm0 }
      val by_length : sorter[string, external]
    end
    Doc.gc_cell = {Doc.value = "x"}
    Doc.read_cell = <fun>
    Doc.by_length = {Doc.cmp = <fun>}
    === learn_stag.md:1375
    module Doc : sig
      val apply : (string -> int) -> int
      val local_ok : int
      val fs : list[string -> int]
      type tagged['m0 : mode] = { payload : string @@ 'm0 }
      val widen : tagged[gc] -> tagged[external]
    end
    Doc.apply = <fun>
    Doc.local_ok = 1
    Doc.fs = Cons (Box.make (<fun>, Nil))
    Doc.widen = <fun>
    === learn_stag.md:1384
    File "doc.stag", line 1386, characters 45-51:
    1386 | let bad = apply (fun (s : string) -> let g @ global = s in String.length g)
                                                        ^^^^^^
    Error: This is regional, because it is annotated local (at doc.stag:1385:24-29), then s is passed to the function (at doc.stag:1386:16-75), then s is used (at doc.stag:1386:54-55), then it is bound by an annotated let (at doc.stag:1386:45-51), but must be at most global, because it is annotated global (at doc.stag:1386:45-51)
    === learn_stag.md:1390
    File "doc.stag", line 1393, characters 16-17:
    1393 | let bad = widen p
                           ^
    Error: This expression has type ptr[string] but an expression was expected of type ptr[string @@ external]
    Their modes differ: The modes external and gc must be equal, because the types are unified
    === learn_stag.md:1409
    module Doc : sig
      val id : 'a @ 'm0 -> 'a @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
      type r = { x : string @@ gc; y : string }
      val get_x : r @ 'm0 -> string @ 'm1 with stage('m0) <= stage('m1) and meet(provenance('m0), gc) <= provenance('m1) and release(locality('m0)) <= locality('m1)
      val embed : 'a @ 'm0 -> <'a @ 'm1>{..'b} @ 'm2 with portable <= 'm0 and access('m0) <= access('m1) and 'm0 <= global portable gc and gc <= 'm2
      val mk : ptr[int] @ 'm0 -> ptr[int @@ _] @ 'm1 with local <= 'm0 and local nonportable gc <= 'm1
      val same : string @ 'm0 -> string @ 'm0 with release(locality('m0)) <= locality('m0)
      val static_if : 'a @ 'm0 -> 'a @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and provenance('m1) <= static_if_const(stage('m0))
    end
    Doc.id = <fun>
    Doc.get_x = <fun>
    Doc.embed = <fun>
    Doc.mk = <fun>
    Doc.same = <fun>
    Doc.static_if = <fun>
    === learn_stag.md:1438
    module Doc : sig
      module Modes_sig : sig
        val map_global : ('a -> 'b) -> list['a] -> list['b]
        val first_or : option['a] -> 'a -> 'a
        val init_chars : int -> (int -> char) -> string
      end
      val mapped : list[int]
      val mapped_s : string
      val picked : int
      val chars : string
    end
    Doc.Modes_sig.map_global = <fun>
    Doc.Modes_sig.first_or = <fun>
    Doc.Modes_sig.init_chars = <fun>
    Doc.mapped = Cons (Box.make (2, Cons (Box.make (3, Cons (Box.make (4, Nil))))))
    Doc.mapped_s = "(2 3 4)"
    Doc.picked = 9
    Doc.chars = "aaa"
    === learn_stag.md:1478
    module Doc : sig
      val m : Core.Map.t[int, string, portable]
      val wide : Core.Map.t[int, string, external]
      val size : unit -> int
      val three : int
      val keywords : Core.Map.t[string, int, 'm0]
      val is_let : bool
      val static_keywords : Core.Map.t[string, int, 'm0]
      val cache : Core.Lru.t[int, string, gc]
      val used : option[string]
    end
    Doc.m = Core.Map.Node (Box.make {Core.Map.left = Core.Map.Empty; key = 1; value = "a"; right = Core.Map.Node (Box.make {Core.Map.left = Core.Map.Empty; key = 2; value = "b"; right = Core.Map.Empty; height = 1}); height = 2})
    Doc.wide = Core.Map.Node (Box.make {Core.Map.left = Core.Map.Empty; key = 1; value = "a"; right = Core.Map.Node (Box.make {Core.Map.left = Core.Map.Empty; key = 2; value = "b"; right = Core.Map.Empty; height = 1}); height = 2})
    Doc.size = <fun>
    Doc.three = 3
    Doc.keywords = Core.Map.Node (Box.make {Core.Map.left = Core.Map.Node (Box.make {Core.Map.left = Core.Map.Empty; key = "in"; value = 2; right = Core.Map.Empty; height = 1}); key = "let"; value = 1; right = Core.Map.Empty; height = 2})
    Doc.is_let = true
    Doc.static_keywords = Core.Map.Node (Box.make {Core.Map.left = Core.Map.Node (Box.make {Core.Map.left = Core.Map.Empty; key = "in"; value = 2; right = Core.Map.Empty; height = 1}); key = "let"; value = 1; right = Core.Map.Empty; height = 2})
    Doc.cache = {Core.Lru.capacity = 2; compare = <fun>; index = Ptr.make (Core.Map.Node (Box.make {Core.Map.left = Core.Map.Empty; key = 2; value = Ptr.make {Core.Lru.key = 2; value = "b"; prev = Core.Lru.Entry (Ptr.make {Core.Lru.key = 3; value = "c"; prev = Core.Lru.Nil; next = Core.Lru.Entry <cycle>}); next = C...
    Doc.used = None
    === learn_stag.md:1501
    File "doc.stag", line 1503, characters 54-59:
    1503 | let as_external : Core.Lru.t[int, string, external] = cache
                                                                 ^^^^^
    Error: This expression has type Core.Lru.t[int, string, gc] but an expression was expected of type Core.Lru.t[int, string, external]
    Their modes differ: The modes external and gc must be equal, because the types are unified
    === learn_stag.md:1518
    module Doc : sig
      val args : list[string]
      val missing : string
      val echo_then_exit : int -> 'a
      val copy : string -> string -> unit
      val warn : string -> unit
    end
    Doc.args = Nil
    Doc.missing = "/nonexistent/stag.txt: No such file or directory"
    Doc.echo_then_exit = <fun>
    Doc.copy = <fun>
    Doc.warn = <fun>
    === learn_stag.md:1543
    File "doc.stag", line 1544, characters 8-44:
    1544 | let x = .~(write_file "out.txt" ""; .< 1 >.)
                   ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: This toplevel splice failed at compile time: write_file can't be called at compile time
    File "doc.stag", line 1544, characters 11-34:
    1544 | let x = .~(write_file "out.txt" ""; .< 1 >.)
                      ^^^^^^^^^^^^^^^^^^^^^^^
    Note: The error was raised here
    === learn_stag.md:1557
    module Doc : sig
      val labs : int -> int
      val a : int
      val strlen : string -> int
      val n : int
      val toupper : int -> int
      val upper : char
    end
    Doc.labs = <fun>
    Doc.a = 42
    Doc.strlen = <fun>
    Doc.n = 5
    Doc.toupper = <fun>
    Doc.upper = 'A'
    === learn_stag.md:1568
    File "doc.stag", line 1569, characters 18-34:
    1569 | external getenv : string -> string = "getenv"
                             ^^^^^^^^^^^^^^^^
    Error: The external getenv has no C signature: string would be returned by C as a pointer, which is not supported yet
    |}]
;;

let%expect_test "Doc_blocks" =
  let document =
    {|
# A doc

```ocaml
not stag
```

```stag
let x = 1 (* val x : int = 1 *)
(* (* nested *) prints: hi *)
(* type t = A *) (* exception E *) (* Error: bad *) (* just a comment *)
```

```stag-error modes
let y = (* val y : int -> int *) 2
```

```stag-project
-- a/stag
(library (name a))
-- a/a.stag
let z = 3
```
|}
  in
  let blocks = Doc_blocks.parse document in
  List.iter blocks ~f:(fun block ->
    print_s [%sexp (block.kind : Doc_blocks.Kind.t), (block.modes : bool)];
    print_s [%sexp (Doc_blocks.claims block.code : Claim.t list)]);
  [%expect
    {|
    (Program false)
    ((Item "val x : int") (Value (name x) (value 1)) (Item "type t = A")
     (Item "exception E") (Error bad))
    (Error true)
    ((Item "val y : int -> int"))
    (Project false)
    ()
    |}];
  let block = List.nth_exn blocks 1 in
  (* Code keeps the document's line numbers. *)
  print_s
    [%sexp
      (List.findi (String.split_lines block.code) ~f:(fun _ line ->
         String.is_prefix line ~prefix:"let y")
       |> Option.map ~f:(fun (i, _) -> i + 1)
       : int option)
      , (block.line : int)];
  print_s
    [%sexp
      (Doc_blocks.project_files (List.nth_exn blocks 2).code
       : (string * string) list)];
  [%expect
    {|
    ((15) 14)
    ((a/stag "(library (name a))\n") (a/a.stag "let z = 3\n"))
    |}];
  print_s
    [%sexp
      (Doc_blocks.signature_items
         {|module M : sig
  val f :
    int -> int
  type t = A
end
val g : int
|}
       : string list)];
  [%expect
    {| ("module M : sig" "val f : int -> int" "type t = A" end "val g : int") |}];
  List.iter
    [ "```stag-bogus\n```\n"; "```stag\nlet x = 1\n" ]
    ~f:(fun document ->
      print_s
        [%sexp
          (Or_error.try_with (fun () -> Doc_blocks.parse document)
           : Doc_blocks.Block.t list Or_error.t)]);
  [%expect
    {|
    (Error ("unknown code block" (info stag-bogus) (line 1)))
    (Error "unclosed code block")
    |}]
;;
