open! Import

let eval_stdout contents =
  let output = Buffer.create 64 in
  let driver =
    match
      Driver.check_files
        ~interpreter:Treewalk.interpreter
        ~output:(Buffer.add_string output)
        [ { Source_file.path = "t.stag"; contents } ]
    with
    | Ok d -> d
    | Error errors ->
      raise_s [%message "Check failed" (errors : Driver.Error.t list)]
  in
  Driver.eval driver |> Or_error.ok_exn;
  print_string (Buffer.contents output)
;;

let%expect_test "polymorphic array literal function inside compound values" =
  eval_stdout
    {|
let fst p = match p with (x, _) -> x
let mk x y = [| x; y |]
let fs = (mk, 0)

type holder['a] = { f : 'a }
let rec_fs = { f = mk }

type box_fn['a] = Wrap of 'a
let ctor_fs = Wrap mk
let unwrap b = match b with Wrap f -> f

let poly_fs = { `f = mk }

let main =
  let a = fst fs 1 2 in
  print_int a.[0]; print_string " "; print_int a.[1]; print_endline "";
  let b = fst fs "first" "second" in
  print_string b.[0]; print_string " "; print_endline b.[1];
  let c = rec_fs.f 10 20 in
  print_int c.[0]; print_string " "; print_int c.[1]; print_endline "";
  let d = unwrap ctor_fs 30 40 in
  print_int d.[0]; print_string " "; print_int d.[1]; print_endline "";
  let e = poly_fs.`f 50 60 in
  print_int e.[0]; print_string " "; print_int e.[1]; print_endline ""
|};
  [%expect {|
    1 2
    first second
    10 20
    30 40
    50 60
    |}]
;;

let%expect_test "polymorphic Array.make inside a tuple respects distinct \
                 elements and concrete capacity limit"
  =
  eval_stdout
    {|
let fst p = match p with (x, _) -> x
let mk_n n x = Array.make n x
let fs = (mk_n, 0)

let main =
  let a = fst fs 3 10 in
  a.[1] <- 20;
  a.[2] <- 30;
  print_int a.[0]; print_string " ";
  print_int a.[1]; print_string " ";
  print_int a.[2]; print_endline "";
  match fst fs 9007199254740992 42 with
  | _ -> print_endline "unexpected ok"
  | exception Invalid_argument msg -> print_endline msg
|};
  [%expect {|
    10 20 30
    Array.make
    |}]
;;

let%expect_test "Array_buf without concrete layout never shares Storage.Zero" =
  let module Value = Treewalk.Value in
  let module Buf = Value.Array_buf in
  let buf =
    Buf.create ~dummy:Value.Unit [ Value.Int 1L; Value.Int 2L ]
    |> Option.value_exn
  in
  let addr buf i =
    let data, index = Buf.address buf i in
    Value.Element { data; index }
  in
  let same_cell = Value.same_cell (addr buf 0) (addr buf 1) in
  let v0 = Buf.get buf 0L |> Option.value_exn in
  let v1 = Buf.get buf 1L |> Option.value_exn in
  print_s [%message (same_cell : bool) (v0 : Value.t) (v1 : Value.t)];
  let made = Buf.make 3L (Value.Int 10L) |> Option.value_exn in
  ignore (Buf.set made 1L (Value.Int 20L) : bool);
  let elems = List.init 3 ~f:(fun i -> Buf.get_unchecked made i) in
  print_s [%message (elems : Value.t list)];
  [%expect
    {|
    ((same_cell false) (v0 1) (v1 2))
    (elems (10 20 10))
    |}]
;;

let%expect_test "shared generalized DAG instantiates in O(depth)" =
  let depth = 12 in
  let type_defs =
    "type t0['a] = T0 of 'a"
    :: List.init depth ~f:(fun i ->
      sprintf "type t%d['a] = T%d of t%d['a] * t%d['a]" (i + 1) (i + 1) i i)
    |> String.concat ~sep:"\n"
  in
  let chain prefix init =
    sprintf "let %s0 = T0 %s" prefix init
    :: List.init depth ~f:(fun i ->
      sprintf
        "let %s%d = T%d (%s%d, %s%d)"
        prefix
        (i + 1)
        (i + 1)
        prefix
        i
        prefix
        i)
    |> String.concat ~sep:"\n"
  in
  let unwrap_defs =
    "let get0 d = match d with T0 x -> x"
    :: List.init depth ~f:(fun i ->
      sprintf
        "let get%d d = match d with T%d (l, _) -> get%d l"
        (i + 1)
        (i + 1)
        i)
    |> String.concat ~sep:"\n"
  in
  eval_stdout
    (sprintf
       {|
%s
%s

let fst p = match p with (x, _) -> x
let snd p = match p with (_, y) -> y
let mk_pair x = [| x; x |]

%s
let shared_none = (n12, mk_pair)

%s
let shared_fn = (f12, mk_pair)

let check_int_opt (x : option[int]) =
  match x with
  | None -> 0
  | Some n -> n

let check_str_opt (x : option[string]) =
  match x with
  | None -> "none"
  | Some s -> s

let main =
  let p1 = get12 n12 in
  let p2 = get12 n12 in
  let a = snd shared_none 7 in
  let b = snd shared_none "ok" in
  let c = snd shared_fn 11 in
  let d = snd shared_fn "hi" in
  let f = get12 (fst shared_fn) in
  print_int (check_int_opt (fst p1)); print_string " ";
  print_string (check_str_opt (snd p2)); print_string " ";
  print_int a.[0]; print_string " ";
  print_string b.[1]; print_string " ";
  print_int c.[0]; print_string " ";
  print_string d.[1]; print_string " ";
  print_int (f 41); print_endline ""
|}
       type_defs
       unwrap_defs
       (chain "n" "(None, None)")
       (chain "f" "(fun x -> Int.add x 1)"));
  [%expect {| 0 none 7 ok 11 hi 42 |}]
;;

let%expect_test "large monomorphic value paired with polymorphic function \
                 skips monomorphic subtree on lookup"
  =
  let depth = 12 in
  let type_defs =
    "type t0['a] = T0 of 'a"
    :: List.init depth ~f:(fun i ->
      sprintf "type t%d['a] = T%d of t%d['a] * t%d['a]" (i + 1) (i + 1) i i)
    |> String.concat ~sep:"\n"
  in
  let mono_defs =
    "let m0 = T0 1"
    :: List.init depth ~f:(fun i ->
      sprintf "let m%d = T%d (m%d, m%d)" (i + 1) (i + 1) i i)
    |> String.concat ~sep:"\n"
  in
  eval_stdout
    (sprintf
       {|
%s
%s
let mk_pair x = [| x; x |]
let pair_with_poly = (m12, mk_pair)
let snd p = match p with (_, y) -> y

let loop i acc =
  match Int.le i 0 with
  | true -> acc
  | false ->
    let a = snd pair_with_poly i in
    loop (Int.sub i 1) (Int.add acc a.[0])

let main =
  let total = loop 1000 0 in
  let s = snd pair_with_poly "done" in
  print_int total; print_string " "; print_endline s.[1]
|}
       type_defs
       mono_defs);
  [%expect {| 500500 done |}]
;;

let%expect_test "embedded and pattern-captured polymorphic containers \
                 instantiate array layouts"
  =
  eval_stdout
    {|
let fst p = match p with (x, _) -> x
let mk x y = [| x; y |]

let from_match =
  match ((mk, 1), 2) with
  | (p, _) -> fun x y -> fst p x y

let main =
  let a = from_match 10 20 in
  let b = from_match "left" "right" in
  let p = (mk, ()) in
  let c = Stag.Code.run .< fst p 30 40 >. in
  let d = Stag.Code.run .< fst p "x" "y" >. in
  print_int a.[0]; print_string " "; print_int a.[1]; print_string " ";
  print_string b.[0]; print_string " "; print_string b.[1]; print_string " ";
  print_int c.[0]; print_string " "; print_int c.[1]; print_string " ";
  print_string d.[0]; print_string " "; print_endline d.[1]
|};
  [%expect {| 10 20 left right 30 40 x y |}]
;;
