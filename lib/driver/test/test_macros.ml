open! Import

let check = File_check.check
let check_files = File_check.check_files

let check_both ?run src =
  check ?run src;
  print_endline "-- runtime_eval --";
  check ~interpreter:Stag_runtime_eval.interpreter ?run src
;;

let%expect_test "per-item %apply in signatures (all keywords, .Path and \
                 .(expr))"
  =
  let src =
    {|
let id_sig (item : Stag.Sig_item.t) : list[Stag.Sig_item.t] = [item]

let dup_val (suffix : string) (item : Stag.Sig_item.t) : list[Stag.Sig_item.t] =
  match item with
  | Stag.Sig_item.Val v ->
    [item;
     Stag.Sig_item.Val
       {`name = String.append v.`name suffix; `mut_ = v.`mut_; `ty = v.`ty}]
  | _ -> [item]

let derive_sig (item : Stag.Sig_item.t) : list[Stag.Sig_item.t] =
  match item with
  | Stag.Sig_item.Type d ->
    let t_con = Stag.Type_expr.con d.`name [] in
    let show_ty =
      Stag.Type_expr.Arrow (Ptr.make (t_con, Stag.Type_expr.con "string" []))
    in
    [item;
     Stag.Sig_item.Val
       {`name = String.append "show_" d.`name; `mut_ = false; `ty = show_ty}]
  | _ -> [item]

module type Base = sig
  val base_v : int
end

module type T_helper = sig
  val h : int
end

module Impl_helper : T_helper = struct
  let h = 1
end

module type Show = sig
  type t
  val show : t -> string
end

module type All_sig = sig
  val%apply.Stag.Sig.const_vals a : int
  val%apply.id_sig mut m : int
  val%apply.(dup_val "_2") b : int
  type%apply.derive_sig color = Red | Green
  exception%apply.id_sig Boom of int
  module%apply.id_sig Sub : T_helper
  module%apply.id_sig Alias = Impl_helper
  module%apply.id_sig F (X : T_helper) : T_helper
  module type%apply.id_sig Inner = T_helper
  implicit module%apply.id_sig Show_int : Show with type t = int
  include%apply.id_sig Base
end

module M : All_sig = struct
  let a = 1
  let mut m = 0
  let b = 2
  let b_2 = 3
  type color = Red | Green
  let show_color c =
    match c with
    | Red -> "Red"
    | Green -> "Green"
  exception Boom of int
  module Sub = struct
    let h = 10
  end
  module Alias = Impl_helper
  module F (X : T_helper) = struct
    let h = X.h
  end
  module type Inner = T_helper
  implicit module Show_int : Show with type t = int = struct
    type t = int
    let show _ = "int"
  end
  let base_v = 99
end

let ct = .~(match Int.equal M.a 1 with | true -> .< Int.add M.b M.b_2 >. | false -> .< 0 >.)
let out = print_int ct
|}
  in
  check_both ~run:true src;
  [%expect
    {|
    module A : sig
      val id_sig : Stag.Module_type.Item.t -> list[Stag.Module_type.Item.t]
      val dup_val : string -> Stag.Module_type.Item.t -> list[Stag.Module_type.Item.t]
      val derive_sig : Stag.Module_type.Item.t -> list[Stag.Module_type.Item.t]
      module type Base = sig
        val base_v : int
      end
      module type T_helper = sig
        val h : int
      end
      module Impl_helper : sig
        val h : int
      end
      module type Show = sig
        type t
        val show : t -> string
      end
      module type All_sig = sig
        val a : int @@ const
        val mut m : int
        val b : int
        val b_2 : int
        type color = Red | Green
        val show_color : color -> string
        exception Boom of int
        module Sub : sig
          val h : int
        end
        module Alias = Impl_helper
        module F (X : sig
          val h : int
        end) : sig
          val h : int
        end
        module type Inner = sig
          val h : int
        end
        implicit module Show_int : Show with type t = int
        val base_v : int
      end
      module M : sig
        val a : int
        val mut m : int
        val b : int
        val b_2 : int
        type color = Red | Green
        val show_color : color -> string
        exception Boom of int
        module Sub : sig
          val h : int
        end
        module Alias = Impl_helper
        module F (X : sig
          val h : int
        end) : sig
          val h : int
        end
        module type Inner = sig
          val h : int
        end
        implicit module Show_int : Show with type t = int
        val base_v : int
      end
      val ct : int
      val out : unit
    end
    --- output ---
    5-- runtime_eval --
    module A : sig
      val id_sig : Stag.Module_type.Item.t -> list[Stag.Module_type.Item.t]
      val dup_val : string -> Stag.Module_type.Item.t -> list[Stag.Module_type.Item.t]
      val derive_sig : Stag.Module_type.Item.t -> list[Stag.Module_type.Item.t]
      module type Base = sig
        val base_v : int
      end
      module type T_helper = sig
        val h : int
      end
      module Impl_helper : sig
        val h : int
      end
      module type Show = sig
        type t
        val show : t -> string
      end
      module type All_sig = sig
        val a : int @@ const
        val mut m : int
        val b : int
        val b_2 : int
        type color = Red | Green
        val show_color : color -> string
        exception Boom of int
        module Sub : sig
          val h : int
        end
        module Alias = Impl_helper
        module F (X : sig
          val h : int
        end) : sig
          val h : int
        end
        module type Inner = sig
          val h : int
        end
        implicit module Show_int : Show with type t = int
        val base_v : int
      end
      module M : sig
        val a : int
        val mut m : int
        val b : int
        val b_2 : int
        type color = Red | Green
        val show_color : color -> string
        exception Boom of int
        module Sub : sig
          val h : int
        end
        module Alias = Impl_helper
        module F (X : sig
          val h : int
        end) : sig
          val h : int
        end
        module type Inner = sig
          val h : int
        end
        implicit module Show_int : Show with type t = int
        val base_v : int
      end
      val ct : int
      val out : unit
    end
    --- output ---
    5
    |}]
;;

let%expect_test "per-item %apply in structures (all keywords, .Path and \
                 .(expr))"
  =
  let src =
    {|
let id_top (tl : Stag.Toplevel.t) : list[Stag.Toplevel.t] = [tl]

let dup_let (suffix : string) (tl : Stag.Toplevel.t) : list[Stag.Toplevel.t] =
  match tl with
  | Stag.Toplevel.Let (name, ips, bs, ann, body) ->
    [tl; Stag.Toplevel.Let (String.append name suffix, ips, bs, ann, body)]
  | _ -> [tl]

let derive_tag (tl : Stag.Toplevel.t) : list[Stag.Toplevel.t] =
  match tl with
  | Stag.Toplevel.Type d ->
    let fn =
      Stag.Toplevel.let_
        (String.append d.`name "_name")
        ["_"]
        (Stag.Expr.string d.`name)
    in
    [tl; fn]
  | _ -> [tl]

module type S = sig
  val v : int
end

module type Show = sig
  type t
  val show : t -> string
end

let%apply.(dup_let "_copy") x = 10
let%apply.id_top nonrec nr = 20
let%apply.id_top mut counter = 0
type%apply.derive_tag color = Red | Blue
exception%apply.id_top Oops of int
module%apply.id_top Plain = struct
  let v = 1
end
module%apply.id_top Sealed : S = struct
  let v = 2
end
module%apply.id_top Alias = Plain
module%apply.id_top F (X : S) = struct
  let v = Int.add X.v 1
end
module type%apply.id_top My_sig = S
implicit module%apply.id_top Show_int : Show with type t = int = struct
  type t = int
  let show _ = "int"
end
include%apply.id_top .~(.< struct let from_inc = 7 end >.)

let res =
  Int.add
    (Int.add x x_copy)
    (Int.add nr (Int.add Plain.v (Int.add Sealed.v (Int.add Alias.v from_inc))))

let out =
  print_string (color_name Red);
  print_string ":";
  print_int res
|}
  in
  check_both ~run:true src;
  [%expect
    {|
    module A : sig
      val id_top : Stag.Toplevel.t -> list[Stag.Toplevel.t]
      val dup_let : string -> Stag.Toplevel.t -> list[Stag.Toplevel.t]
      val derive_tag : Stag.Toplevel.t -> list[Stag.Toplevel.t]
      module type S = sig
        val v : int
      end
      module type Show = sig
        type t
        val show : t -> string
      end
      val x : int
      val x_copy : int
      val nr : int
      val mut counter : int
      type color = Red | Blue
      val color_name : 'a -> string
      exception Oops of int
      module Plain : sig
        val v : int
      end
      module Sealed : sig
        val v : int
      end
      module Alias = Plain
      module F (X : sig
        val v : int
      end) : sig
        val v : int
      end
      module type My_sig = sig
        val v : int
      end
      implicit module Show_int : Show with type t = int
      val from_inc : int
      val res : int
      val out : unit
    end
    --- output ---
    color:51-- runtime_eval --
    module A : sig
      val id_top : Stag.Toplevel.t -> list[Stag.Toplevel.t]
      val dup_let : string -> Stag.Toplevel.t -> list[Stag.Toplevel.t]
      val derive_tag : Stag.Toplevel.t -> list[Stag.Toplevel.t]
      module type S = sig
        val v : int
      end
      module type Show = sig
        type t
        val show : t -> string
      end
      val x : int
      val x_copy : int
      val nr : int
      val mut counter : int
      type color = Red | Blue
      val color_name : 'a -> string
      exception Oops of int
      module Plain : sig
        val v : int
      end
      module Sealed : sig
        val v : int
      end
      module Alias = Plain
      module F (X : sig
        val v : int
      end) : sig
        val v : int
      end
      module type My_sig = sig
        val v : int
      end
      implicit module Show_int : Show with type t = int
      val from_inc : int
      val res : int
      val out : unit
    end
    --- output ---
    color:51
    |}]
;;

let%expect_test "block include%apply in signatures and structures" =
  let src =
    {|
let sig_const_all (items : list[Stag.Sig_item.t]) : list[Stag.Sig_item.t] =
  Stag.Sig.concat_map Stag.Sig.const_vals items

let add_sum_let (items : list[Stag.Toplevel.t]) : list[Stag.Toplevel.t] =
  let extra =
    Stag.Toplevel.let_
      "total"
      []
      (Stag.Expr.apply (Stag.Expr.var "Int.add") [Stag.Expr.var "a"; Stag.Expr.var "b"])
  in
  Stag.append items [extra]

module type S = sig
  include%apply.sig_const_all (sig
    val a : int
    val b : int
  end)
  val total : int
end

module M : S = struct
  include%apply.add_sum_let (struct
    let a = 15
    let b = 27
  end)
end

let ct = .~(match Int.equal M.a 15 with | true -> .< M.total >. | false -> .< 0 >.)
let out = print_int ct
|}
  in
  check_both ~run:true src;
  [%expect
    {|
    module A : sig
      val sig_const_all : list[Stag.Module_type.Item.t] -> list[Stag.Module_type.Item.t]
      val add_sum_let : list[Stag.Toplevel.t] -> list[Stag.Toplevel.t]
      module type S = sig
        val a : int @@ const
        val b : int @@ const
        val total : int
      end
      module M : sig
        val a : int
        val b : int
        val total : int
      end
      val ct : int
      val out : unit
    end
    --- output ---
    42-- runtime_eval --
    module A : sig
      val sig_const_all : list[Stag.Module_type.Item.t] -> list[Stag.Module_type.Item.t]
      val add_sum_let : list[Stag.Toplevel.t] -> list[Stag.Toplevel.t]
      module type S = sig
        val a : int @@ const
        val b : int @@ const
        val total : int
      end
      module M : sig
        val a : int
        val b : int
        val total : int
      end
      val ct : int
      val out : unit
    end
    --- output ---
    42
    |}]
;;

let%expect_test "default %apply in signatures: scoping, switching, clearing, \
                 outer-on-inner composition, and evaluated once"
  =
  let src =
    {|
let mk_const_once (_ : unit) : Stag.Sig_item.t -> list[Stag.Sig_item.t] =
  print_string "[eval-sig-default]";
  Stag.Sig.const_vals

let derive_val (item : Stag.Sig_item.t) : list[Stag.Sig_item.t] =
  match item with
  | Stag.Sig_item.Type d ->
    [item;
     Stag.Sig_item.Val
       {`name = String.append "default_" d.`name;
        `mut_ = false;
        `ty = Stag.Type_expr.con d.`name []}]
  | _ -> [item]

module type S = sig
  val before_default : int

  default %apply.(mk_const_once ())
  val x : int
  val y : int
  type%apply.derive_val t = T

  module Nested : sig
    val nested_v : int
  end

  val still_const : int

  default %apply.Stag.Sig.id
  val after_clear : int
end

module M : S = struct
  let before_default = 1
  let x = 2
  let y = 3
  type t = T
  let default_t = T
  module Nested = struct
    let nested_v = 4
  end
  let still_const = 5
  let after_clear = 6
end
|}
  in
  check_both src;
  [%expect
    {|
    [eval-sig-default]module A : sig
      val mk_const_once : unit -> Stag.Module_type.Item.t -> list[Stag.Module_type.Item.t]
      val derive_val : Stag.Module_type.Item.t -> list[Stag.Module_type.Item.t]
      module type S = sig
        val before_default : int
        val x : int @@ const
        val y : int @@ const
        type t = T
        val default_t : t @@ const
        module Nested : sig
          val nested_v : int
        end
        val still_const : int @@ const
        val after_clear : int
      end
      module M : sig
        val before_default : int
        val x : int
        val y : int
        type t = T
        val default_t : t
        module Nested : sig
          val nested_v : int
        end
        val still_const : int
        val after_clear : int
      end
    end
    -- runtime_eval --
    [eval-sig-default]module A : sig
      val mk_const_once : unit -> Stag.Module_type.Item.t -> list[Stag.Module_type.Item.t]
      val derive_val : Stag.Module_type.Item.t -> list[Stag.Module_type.Item.t]
      module type S = sig
        val before_default : int
        val x : int @@ const
        val y : int @@ const
        type t = T
        val default_t : t @@ const
        module Nested : sig
          val nested_v : int
        end
        val still_const : int @@ const
        val after_clear : int
      end
      module M : sig
        val before_default : int
        val x : int
        val y : int
        type t = T
        val default_t : t
        module Nested : sig
          val nested_v : int
        end
        val still_const : int
        val after_clear : int
      end
    end
    |}]
;;

let%expect_test "default %apply in structures: scoping, switching, mutual \
                 recursion, outer-on-inner, and evaluated once"
  =
  let src =
    {|
let dup_once (prefix : string) : Stag.Toplevel.t -> list[Stag.Toplevel.t] =
  print_string "[eval-struct-default:";
  print_string prefix;
  print_string "]";
  fun (tl : Stag.Toplevel.t) ->
    match tl with
    | Stag.Toplevel.Let (name, ips, bs, ann, body) ->
      [tl; Stag.Toplevel.Let (String.append prefix name, ips, bs, ann, body)]
    | _ -> [tl]

let add_helper (tl : Stag.Toplevel.t) : list[Stag.Toplevel.t] =
  match tl with
  | Stag.Toplevel.Type d ->
    [tl; Stag.Toplevel.let_ (String.append "mk_" d.`name) [] (Stag.Expr.int 7)]
  | _ -> [tl]

let id_top (tl : Stag.Toplevel.t) : list[Stag.Toplevel.t] = [tl]

default %apply.(dup_once "d1_")
let a = 1
let b = Int.add a 2
let even n = match Int.equal n 0 with | true -> true | false -> odd (Int.sub n 1)
let odd n = match Int.equal n 0 with | true -> false | false -> even (Int.sub n 1)

type%apply.add_helper tag = Tag

module Inner = struct
  let inner_x = 10
end

default %apply.id_top
let plain = 99

let out =
  print_int (Int.add (Int.add d1_a d1_b) (Int.add d1_mk_tag (Int.add Inner.inner_x plain)));
  print_string " ";
  match even 4 with | true -> print_string "even" | false -> print_string "odd"
|}
  in
  check_both ~run:true src;
  [%expect
    {|
    [eval-struct-default:d1_]module A : sig
      val dup_once : string -> Stag.Toplevel.t -> list[Stag.Toplevel.t]
      val add_helper : Stag.Toplevel.t -> list[Stag.Toplevel.t]
      val id_top : Stag.Toplevel.t -> list[Stag.Toplevel.t]
      val a : int
      val d1_a : int
      val b : int
      val d1_b : int
      val even : int -> bool
      val d1_even : int -> bool
      val odd : int -> bool
      val d1_odd : int -> bool
      type tag = Tag
      val mk_tag : int
      val d1_mk_tag : int
      module Inner : sig
        val inner_x : int
      end
      val plain : int
      val out : unit
    end
    --- output ---
    120 even-- runtime_eval --
    [eval-struct-default:d1_]module A : sig
      val dup_once : string -> Stag.Toplevel.t -> list[Stag.Toplevel.t]
      val add_helper : Stag.Toplevel.t -> list[Stag.Toplevel.t]
      val id_top : Stag.Toplevel.t -> list[Stag.Toplevel.t]
      val a : int
      val d1_a : int
      val b : int
      val d1_b : int
      val even : int -> bool
      val d1_even : int -> bool
      val odd : int -> bool
      val d1_odd : int -> bool
      type tag = Tag
      val mk_tag : int
      val d1_mk_tag : int
      module Inner : sig
        val inner_x : int
      end
      val plain : int
      val out : unit
    end
    --- output ---
    120 even
    |}]
;;

let%expect_test "whole-file %%apply in .stag and .stagi, including quoted \
                 runtime code and stacked outer-on-inner"
  =
  let runtime_code_macro =
    {|
let quote_lets (items : list[Stag.Toplevel.t]) : list[Stag.Toplevel.t] =
  let go acc xs =
    match xs with
    | [] -> acc
    | Cons *(item, rest) ->
      (match item with
       | Stag.Toplevel.Let (name, [], params, _, body) ->
         let rhs =
           match params with
           | [] -> body
           | _ -> Stag.Expr.Fun (Ptr.make ([], params, body))
         in
         let quoted =
           Stag.Toplevel.let_
             (String.append name "_code")
             []
             (Stag.Expr.Quote (Ptr.make rhs))
         in
         go (Stag.append acc [item; quoted]) rest
       | _ -> go (Stag.append acc [item]) rest)
  in
  go [] items

let prefix_lets (p : string) (items : list[Stag.Toplevel.t]) : list[Stag.Toplevel.t] =
  let go acc xs =
    match xs with
    | [] -> acc
    | Cons *(item, rest) ->
      (match item with
       | Stag.Toplevel.Let (name, ips, params, ann, body) ->
         go
           (Stag.append acc [Stag.Toplevel.Let (String.append p name, ips, params, ann, body)])
           rest
       | _ -> go (Stag.append acc [item]) rest)
  in
  go [] items

let const_all (items : list[Stag.Sig_item.t]) : list[Stag.Sig_item.t] =
  Stag.Sig.concat_map Stag.Sig.const_vals items
|}
  in
  let run_multi ?interpreter () =
    check_files
      ?interpreter
      ~run:true
      [ "macros.stag", runtime_code_macro
      ; ( "runtime_mod.stag"
        , {|
let helper = 100
%%apply.Macros.quote_lets
let inc x = Int.add x 1
let answer = Int.add helper 23
|}
        )
      ; ( "stacked.stag"
        , {|
%%apply.(Macros.prefix_lets "outer_")
%%apply.(Macros.prefix_lets "inner_")
let v = 42
|}
        )
      ; ( "sig_rest.stagi"
        , {|
val plain : int
%%apply.Macros.const_all
val x : int
val y : int
|}
        )
      ; "sig_rest.stag", {|
let plain = 0
let x = 1
let y = 2
|}
      ; ( "main.stag"
        , {|
let f_run = Stag.Code.run Runtime_mod.inc_code
let ans_run = Stag.Code.run Runtime_mod.answer_code
let ct_from_stagi = .~(match Int.equal Sig_rest.x 1 with | true -> .< Sig_rest.y >. | false -> .< 0 >.)
let out =
  print_int (f_run 40);
  print_string " ";
  print_int ans_run;
  print_string " ";
  print_int Stacked.outer_inner_v;
  print_string " ";
  print_int ct_from_stagi
|}
        )
      ]
  in
  run_multi ();
  print_endline "-- runtime_eval --";
  run_multi ~interpreter:Stag_runtime_eval.interpreter ();
  [%expect
    {|
    module Macros : sig
      val quote_lets : list[Stag.Toplevel.t] -> list[Stag.Toplevel.t]
      val prefix_lets : string -> list[Stag.Toplevel.t] -> list[Stag.Toplevel.t]
      val const_all : list[Stag.Module_type.Item.t] -> list[Stag.Module_type.Item.t]
    end
    module Runtime_mod : sig
      val helper : int
      val inc : int -> int
      val inc_code : <int -> int>{..'a}
      val answer : int
      val answer_code : <int>{..'a}
    end
    module Stacked : sig
      val outer_inner_v : int
    end
    module Sig_rest : sig
      val plain : int
      val x : int
      val y : int
    end
    module Main : sig
      val f_run : int -> int
      val ans_run : int
      val ct_from_stagi : int
      val out : unit
    end
    --- output ---
    41 123 42 2-- runtime_eval --
    module Macros : sig
      val quote_lets : list[Stag.Toplevel.t] -> list[Stag.Toplevel.t]
      val prefix_lets : string -> list[Stag.Toplevel.t] -> list[Stag.Toplevel.t]
      val const_all : list[Stag.Module_type.Item.t] -> list[Stag.Module_type.Item.t]
    end
    module Runtime_mod : sig
      val helper : int
      val inc : int -> int
      val inc_code : <int -> int>{..'a}
      val answer : int
      val answer_code : <int>{..'a}
    end
    module Stacked : sig
      val outer_inner_v : int
    end
    module Sig_rest : sig
      val plain : int
      val x : int
      val y : int
    end
    module Main : sig
      val f_run : int -> int
      val ans_run : int
      val ct_from_stagi : int
      val out : unit
    end
    --- output ---
    41 123 42 2
    |}]
;;

let%expect_test "default %apply before %%apply composes outer-on-inner" =
  let src =
    {|
let add_suffix (s : string) (item : Stag.Sig_item.t) : list[Stag.Sig_item.t] =
  match item with
  | Stag.Sig_item.Val v ->
    [Stag.Sig_item.Val {`name = String.append v.`name s; `mut_ = v.`mut_; `ty = v.`ty}]
  | _ -> [item]

let dup_items (items : list[Stag.Sig_item.t]) : list[Stag.Sig_item.t] =
  Stag.Sig.concat_map (fun item ->
    match item with
    | Stag.Sig_item.Val v ->
      [item;
       Stag.Sig_item.Val {`name = String.append v.`name "_b"; `mut_ = v.`mut_; `ty = v.`ty}]
    | _ -> [item]) items

module type S = sig
  default %apply.(add_suffix "_def")
  %%apply.dup_items
  val x : int
end

module M : S = struct
  let x_def = 1
  let x_b_def = 2
end
|}
  in
  check_both src;
  [%expect
    {|
    module A : sig
      val add_suffix : string -> Stag.Module_type.Item.t -> list[Stag.Module_type.Item.t]
      val dup_items : list[Stag.Module_type.Item.t] -> list[Stag.Module_type.Item.t]
      module type S = sig
        val x_def : int
        val x_b_def : int
      end
      module M : sig
        val x_def : int
        val x_b_def : int
      end
    end
    -- runtime_eval --
    module A : sig
      val add_suffix : string -> Stag.Module_type.Item.t -> list[Stag.Module_type.Item.t]
      val dup_items : list[Stag.Module_type.Item.t] -> list[Stag.Module_type.Item.t]
      module type S = sig
        val x_def : int
        val x_b_def : int
      end
      module M : sig
        val x_def : int
        val x_b_def : int
      end
    end
    |}]
;;

let%expect_test "expression let%apply (monadic Option.bind, chained, .(expr), \
                 and inside quote)"
  =
  let src =
    {|
let opt_bind (o : option['a]) (f : 'a -> option['b]) : option['b] =
  match o with
  | None -> None
  | Some x -> f x

let bind_macro (e : Stag.Expr.t) : Stag.Expr.t =
  match e with
  | Stag.Expr.Let *(name, [], [], _, rhs, body) ->
    Stag.Expr.apply
      (Stag.Expr.var "opt_bind")
      [rhs; Stag.Expr.fun_ [name] body]
  | _ -> e

let add_n_macro (n : int) (e : Stag.Expr.t) : Stag.Expr.t =
  match e with
  | Stag.Expr.Let *(name, [], [], _, rhs, body) ->
    Stag.Expr.let_
      name
      []
      (Stag.Expr.apply (Stag.Expr.var "Int.add") [rhs; Stag.Expr.int n])
      body
  | _ -> e

let compute (a : option[int]) (b : option[int]) : option[int] =
  let%apply.bind_macro x = a in
  let%apply.bind_macro y = b in
  let%apply.(add_n_macro 10) z = Int.add x y in
  Some z

let quoted_fn =
  .< fun (a : option[int]) ->
       let%apply.bind_macro x = a in
       Some (Int.add x 5) >.

let print_opt o =
  match o with
  | None -> print_string "None"
  | Some n -> print_int n

let out =
  print_opt (compute (Some 3) (Some 4));
  print_string " ";
  print_opt (compute (Some 3) None);
  print_string " ";
  print_opt ((Stag.Code.run quoted_fn) (Some 7))
|}
  in
  check_both ~run:true src;
  [%expect
    {|
    module A : sig
      val opt_bind : option['a] -> ('a -> option['b]) -> option['b]
      val bind_macro : Stag.Expr.t -> Stag.Expr.t
      val add_n_macro : int -> Stag.Expr.t -> Stag.Expr.t
      val compute : option[int] -> option[int] -> option[int]
      val quoted_fn : <option[int] -> option[int]>{..'a}
      val print_opt : option[int] -> unit
      val out : unit
    end
    --- output ---
    17 None 12-- runtime_eval --
    module A : sig
      val opt_bind : option['a] -> ('a -> option['b]) -> option['b]
      val bind_macro : Stag.Expr.t -> Stag.Expr.t
      val add_n_macro : int -> Stag.Expr.t -> Stag.Expr.t
      val compute : option[int] -> option[int] -> option[int]
      val quoted_fn : <option[int] -> option[int]>{..'a}
      val print_opt : option[int] -> unit
      val out : unit
    end
    --- output ---
    17 None 12
    |}]
;;

let%expect_test "recursive macro expansion and depth cap (64) overflow" =
  let sig_loop =
    {|
let loop_sig (item : Stag.Sig_item.t) : list[Stag.Sig_item.t] =
  [Stag.Sig_item.Apply (Ptr.make (Stag.Macro.Path (Stag.Path.Name "loop_sig"), item))]

module type S = sig
  val%apply.loop_sig x : int
end
|}
  in
  check sig_loop;
  print_endline "-- struct loop --";
  let struct_loop =
    {|
let loop_top (tl : Stag.Toplevel.t) : list[Stag.Toplevel.t] =
  [Stag.Toplevel.Apply (Ptr.make (Stag.Macro.Path (Stag.Path.Name "loop_top"), tl))]

let%apply.loop_top x = 1
|}
  in
  check struct_loop;
  print_endline "-- expr loop --";
  let expr_loop =
    {|
let loop_expr (e : Stag.Expr.t) : Stag.Expr.t =
  Stag.Expr.Apply_macro (Ptr.make (Stag.Macro.Path (Stag.Path.Name "loop_expr"), e))

let x =
  let%apply.loop_expr y = 1 in
  y
|}
  in
  check expr_loop;
  [%expect
    {|
    File "a.stag", line 6, characters 2-28:
    6 |   val%apply.loop_sig x : int
          ^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: This declaration splice failed at compile time: Signature splice expansion exceeded maximum depth (64)
    -- struct loop --
    File "a.stag", line 5, characters 0-24:
    5 | let%apply.loop_top x = 1
        ^^^^^^^^^^^^^^^^^^^^^^^^
    Error: This declaration splice failed at compile time: Declaration macro expansion exceeded maximum depth (64)
    -- expr loop --
    File "a.stag", lines 6-7, characters 2-3:
    6 |   let%apply.loop_expr y = 1 in
    7 |   y
    Error: In the expression this splice gave: This splice gave malformed syntax: Expression macro expansion exceeded maximum depth (64)
    Note: The splice gave the expression:
      let%apply.loop_expr y = 1 in
      y
    |}]
;;

let%expect_test "error attribution: untouched sub-nodes keep original loc, \
                 synthesized errors attribute to macro site"
  =
  let src =
    {|
let keep_and_bad (tl : Stag.Toplevel.t) : list[Stag.Toplevel.t] =
  [tl;
   Stag.Toplevel.let_ "synthesized_bad" [] (Stag.Expr.apply (Stag.Expr.var "Int.add") [Stag.Expr.string "oops"; Stag.Expr.int 1])]

let%apply.keep_and_bad ok_orig = Int.add 1 "bad_in_orig"
|}
  in
  check src;
  [%expect
    {|
    File "a.stag", line 6, characters 0-56:
    6 | let%apply.keep_and_bad ok_orig = Int.add 1 "bad_in_orig"
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: In the declaration `let synthesized_bad` generated by this splice: This expression has type string but an expression was expected of type int
    Note: The generated declaration is:
      let synthesized_bad = Int.add "oops" 1
    File "a.stag", line 6, characters 43-56:
    6 | let%apply.keep_and_bad ok_orig = Int.add 1 "bad_in_orig"
                                                   ^^^^^^^^^^^^^
    Error: This expression has type string but an expression was expected of type int
    |}]
;;

let%expect_test "functor Splice_agreement and functor parameter compile-time \
                 rejection for macros"
  =
  let agreeing =
    {|
module type S = sig
  val n : int
end

let id_top (tl : Stag.Toplevel.t) : list[Stag.Toplevel.t] = [tl]

module F (X : S) = struct
  default %apply.id_top
  let y = X.n
end

module A : S = struct
  let n = 5
end

module FA = F (A)
let out = print_int FA.y
|}
  in
  check_both ~run:true agreeing;
  print_endline "-- param rejected --";
  let param_rejected =
    {|
module type Has_macro = sig
  val m : Stag.Toplevel.t -> list[Stag.Toplevel.t] @@ const
end

module F (X : Has_macro) = struct
  let%apply.X.m y = 1
end
|}
  in
  check param_rejected;
  print_endline "-- disagreeing functor structure macro --";
  let disagreeing =
    {|
module type S = sig
  type t
end

module G (X : S) = struct
  type g = X.t
end

let name_of (ty_e : Stag.Type.t['a]) : string =
  match Stag.Type.expr ty_e with
  | Stag.Type_expr.Con (Stag.Path.Ref r, _) ->
    (match Stag.Type_ref.path r with
     | Stag.Type_ref.Path.Program p -> String.concat "." p
     | Stag.Type_ref.Path.Prelude p -> String.concat "." p)
  | _ -> "?"

let reflect_macro (ty_e : Stag.Type.t['a]) (tl : Stag.Toplevel.t) : list[Stag.Toplevel.t] =
  match String.equal (name_of ty_e) "A.G(.A.A).g" with
  | true -> [tl]
  | false -> [tl; Stag.Toplevel.let_ "extra" [] (Stag.Expr.int 1)]

module A = struct
  type t = int
end

module F (O : S) = struct
  module GA = G (A)
  let%apply.(reflect_macro (type GA.g)) y = 0
end

module FA = F (A)
|}
  in
  check disagreeing;
  print_endline "-- disagreeing functor signature macro --";
  let disagreeing_sig =
    {|
module type S = sig
  type t
end

module G (X : S) = struct
  type g = X.t
end

let name_of (ty_e : Stag.Type.t['a]) : string =
  match Stag.Type.expr ty_e with
  | Stag.Type_expr.Con (Stag.Path.Ref r, _) ->
    (match Stag.Type_ref.path r with
     | Stag.Type_ref.Path.Program p -> String.concat "." p
     | Stag.Type_ref.Path.Prelude p -> String.concat "." p)
  | _ -> "?"

let sig_reflect_macro (ty_e : Stag.Type.t['a]) (item : Stag.Sig_item.t) : list[Stag.Sig_item.t] =
  match String.equal (name_of ty_e) "A.G(.A.A).g" with
  | true -> [item]
  | false -> [Stag.Sig_item.Val {`name = "v"; `mut_ = false; `ty = Stag.Type_expr.con "string" []}]

module A = struct
  type t = int
end

module F (O : S) = struct
  module GA = G (A)
  module Inner : sig
    val%apply.(sig_reflect_macro (type GA.g)) v : int
  end = struct
    let v = 1
  end
end

module FA = F (A)
|}
  in
  check disagreeing_sig;
  [%expect
    {|
    module A : sig
      module type S = sig
        val n : int
      end
      val id_top : Stag.Toplevel.t -> list[Stag.Toplevel.t]
      module F (X : sig
        val n : int
      end) : sig
        val y : int
      end
      module A : sig
        val n : int
      end
      module FA = F(A)
      val out : unit
    end
    --- output ---
    5-- runtime_eval --
    module A : sig
      module type S = sig
        val n : int
      end
      val id_top : Stag.Toplevel.t -> list[Stag.Toplevel.t]
      module F (X : sig
        val n : int
      end) : sig
        val y : int
      end
      module A : sig
        val n : int
      end
      module FA = F(A)
      val out : unit
    end
    --- output ---
    5-- param rejected --
    File "a.stag", line 7, characters 12-15:
    7 |   let%apply.X.m y = 1
                    ^^^
    Error: The parameter's value A.F.X.m is used at compile time: a functor's parameters' values are only known per application
    -- disagreeing functor structure macro --
    File "a.stag", line 29, characters 2-45:
    29 |   let%apply.(reflect_macro (type GA.g)) y = 0
           ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: This splice expands differently in the instance A.F(A.A) than in A.F's body: a functor's splices must give the same code for every argument
    -- disagreeing functor signature macro --
    File "a.stag", line 30, characters 4-53:
    30 |     val%apply.(sig_reflect_macro (type GA.g)) v : int
             ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: This splice expands differently in the instance A.F(A.A) than in A.F's body: a functor's splices must give the same code for every argument
    File "a.stag", line 30, characters 4-53:
    30 |     val%apply.(sig_reflect_macro (type GA.g)) v : int
             ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: The value v has type int, which is not as general as the type string of the signature
    File "a.stag", line 32, characters 4-13:
    32 |     let v = 1
             ^^^^^^^^^
    Note: The module defines it here
    |}]
;;

let%expect_test "duplicate/pre-registration checks run after macro expansion" =
  let src =
    {|
let id_top (tl : Stag.Toplevel.t) : list[Stag.Toplevel.t] = [tl]

let drop_all (_ : Stag.Toplevel.t) : list[Stag.Toplevel.t] = []

let rename_x_to_y (tl : Stag.Toplevel.t) : list[Stag.Toplevel.t] =
  match tl with
  | Stag.Toplevel.Let (name, ips, ps, ann, body) ->
    let new_name =
      match String.equal name "x" with
      | true -> "y"
      | false -> name
    in
    [Stag.Toplevel.Let (new_name, ips, ps, ann, body)]
  | _ -> [tl]

let emit_x (_ : Stag.Toplevel.t) : list[Stag.Toplevel.t] =
  [Stag.Toplevel.let_ "x" [] (Stag.Expr.int 20)]

let wrap_in_module (ts : list[Stag.Toplevel.t]) : list[Stag.Toplevel.t] =
  [Stag.Toplevel.Module ("Wrapped", ts)]

module M1 = struct
  let x = 1
  default %apply.rename_x_to_y
  let x = 2
end

module M2 = struct
  default %apply.drop_all
  let x = 1
  default %apply.id_top
  let x = 3
end

module M3 = struct
  let x = 4
  %%apply.wrap_in_module
  let x = 5
end

module M4 = struct
  let x = 10
  default %apply.rename_x_to_y
  let%apply.emit_x dummy = 0
end

let out =
  print_int (Int.add M1.x (Int.add M1.y (Int.add M2.x (Int.add M3.x (Int.add M3.Wrapped.x (Int.add M4.x M4.y))))))
|}
  in
  check_both ~run:true src;
  [%expect
    {|
    module A : sig
      val id_top : Stag.Toplevel.t -> list[Stag.Toplevel.t]
      val drop_all : Stag.Toplevel.t -> list[Stag.Toplevel.t]
      val rename_x_to_y : Stag.Toplevel.t -> list[Stag.Toplevel.t]
      val emit_x : Stag.Toplevel.t -> list[Stag.Toplevel.t]
      val wrap_in_module : list[Stag.Toplevel.t] -> list[Stag.Toplevel.t]
      module M1 : sig
        val x : int
        val y : int
      end
      module M2 : sig
        val x : int
      end
      module M3 : sig
        val x : int
        module Wrapped : sig
          val x : int
        end
      end
      module M4 : sig
        val x : int
        val y : int
      end
      val out : unit
    end
    --- output ---
    45-- runtime_eval --
    module A : sig
      val id_top : Stag.Toplevel.t -> list[Stag.Toplevel.t]
      val drop_all : Stag.Toplevel.t -> list[Stag.Toplevel.t]
      val rename_x_to_y : Stag.Toplevel.t -> list[Stag.Toplevel.t]
      val emit_x : Stag.Toplevel.t -> list[Stag.Toplevel.t]
      val wrap_in_module : list[Stag.Toplevel.t] -> list[Stag.Toplevel.t]
      module M1 : sig
        val x : int
        val y : int
      end
      module M2 : sig
        val x : int
      end
      module M3 : sig
        val x : int
        module Wrapped : sig
          val x : int
        end
      end
      module M4 : sig
        val x : int
        val y : int
      end
      val out : unit
    end
    --- output ---
    45
    |}]
;;

let%expect_test "depth cap 64 blocks include-splice and nested-module recursion"
  =
  print_endline "-- include .~ mutual recursion --";
  let include_cycle =
    {|
let loop_macro (_ : Stag.Toplevel.t) : list[Stag.Toplevel.t] =
  [Stag.Toplevel.Include (Stag.Expr.apply (Stag.Expr.var "emit_apply") [Stag.Expr.int 0])]

let emit_apply (_ : int) : list[Stag.Toplevel.t] =
  [Stag.Toplevel.Apply
     (Ptr.make (Stag.Macro.Path (Stag.Path.Name "loop_macro"), Stag.Toplevel.let_ "x" [] (Stag.Expr.int 1)))]

let%apply.loop_macro x = 1
|}
  in
  check include_cycle;
  print_endline "-- nested struct module recursion --";
  let nested_struct =
    {|
let nest_struct (tl : Stag.Toplevel.t) : list[Stag.Toplevel.t] =
  [Stag.Toplevel.Module
     ("Sub", [Stag.Toplevel.Apply (Ptr.make (Stag.Macro.Path (Stag.Path.Name "nest_struct"), tl))])]

let%apply.nest_struct x = 1
|}
  in
  check nested_struct;
  print_endline "-- nested sig module recursion --";
  let nested_sig =
    {|
let nest_sig (item : Stag.Sig_item.t) : list[Stag.Sig_item.t] =
  [Stag.Sig_item.Module
     ( "Sub"
     , Stag.Module_type.Sig
         [Stag.Sig_item.Apply (Ptr.make (Stag.Macro.Path (Stag.Path.Name "nest_sig"), item))] )]

module type S = sig
  val%apply.nest_sig x : int
end
|}
  in
  check nested_sig;
  [%expect
    {|
    -- include .~ mutual recursion --
    File "a.stag", line 9, characters 0-26:
    9 | let%apply.loop_macro x = 1
        ^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: This declaration splice failed at compile time: Declaration macro expansion exceeded maximum depth (64)
    -- nested struct module recursion --
    File "a.stag", line 6, characters 0-27:
    6 | let%apply.nest_struct x = 1
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: This declaration splice failed at compile time: Declaration macro expansion exceeded maximum depth (64)
    -- nested sig module recursion --
    File "a.stag", line 9, characters 2-28:
    9 |   val%apply.nest_sig x : int
          ^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: In the declaration `module Sub` generated by this splice: This declaration splice failed at compile time: Signature splice expansion exceeded maximum depth (64)
    |}]
;;

let%expect_test "functor splice agreement disambiguates default + explicit \
                 non-idempotent macros"
  =
  let src =
    {|
module type S = sig
  val n : int
end

let suffix_let (tl : Stag.Toplevel.t) : list[Stag.Toplevel.t] =
  match tl with
  | Stag.Toplevel.Let (name, ips, ps, ann, body) ->
    [Stag.Toplevel.Let (String.append name "_1", ips, ps, ann, body)]
  | _ -> [tl]

let suffix_val (item : Stag.Sig_item.t) : list[Stag.Sig_item.t] =
  match item with
  | Stag.Sig_item.Val v ->
    [Stag.Sig_item.Val
       { `name = String.append v.`name "_1"
       ; `mut_ = v.`mut_
       ; `ty = v.`ty
       }]
  | _ -> [item]

module F (X : S) : sig
  default %apply.suffix_val
  val%apply.suffix_val x : int
end = struct
  default %apply.suffix_let
  let%apply.suffix_let x = X.n
end

module A = struct
  let n = 10
end

module B = struct
  let n = 20
end

module FA = F (A)
module FB = F (B)

let out = print_int (Int.add FA.x_1_1 FB.x_1_1)
|}
  in
  check_both ~run:true src;
  [%expect
    {|
    module A : sig
      module type S = sig
        val n : int
      end
      val suffix_let : Stag.Toplevel.t -> list[Stag.Toplevel.t]
      val suffix_val : Stag.Module_type.Item.t -> list[Stag.Module_type.Item.t]
      module F (X : sig
        val n : int
      end) : sig
        val x_1_1 : int
      end
      module A : sig
        val n : int
      end
      module B : sig
        val n : int
      end
      module FA = F(A)
      module FB = F(B)
      val out : unit
    end
    --- output ---
    30-- runtime_eval --
    module A : sig
      module type S = sig
        val n : int
      end
      val suffix_let : Stag.Toplevel.t -> list[Stag.Toplevel.t]
      val suffix_val : Stag.Module_type.Item.t -> list[Stag.Module_type.Item.t]
      module F (X : sig
        val n : int
      end) : sig
        val x_1_1 : int
      end
      module A : sig
        val n : int
      end
      module B : sig
        val n : int
      end
      module FA = F(A)
      module FB = F(B)
      val out : unit
    end
    --- output ---
    30
    |}]
;;

let%expect_test "failing structure macro in functor body reported once" =
  let src =
    {|
module type S = sig
  val n : int
end

let bad_macro (_ : Stag.Toplevel.t) : list[Stag.Toplevel.t] =
  let _ = Int.div 1 0 in
  []

module F (X : S) = struct
  let%apply.bad_macro x = X.n
end

module A = struct
  let n = 1
end

module FA = F (A)
|}
  in
  check src;
  [%expect
    {|
    File "a.stag", line 11, characters 2-29:
    11 |   let%apply.bad_macro x = X.n
           ^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: This declaration splice failed at compile time: Uncaught exception Division_by_zero
    File "a.stag", line 7, characters 10-21:
    7 |   let _ = Int.div 1 0 in
                  ^^^^^^^^^^^
    Note: The error was raised here
    |}]
;;

let%expect_test "expression macro inside compile-time splice, expect_test, \
                 error handling, and functor quote"
  =
  print_endline "-- let%apply inside compile-time splice --";
  let in_splice =
    {|
let wrap_add_one (e : Stag.Expr.t) : Stag.Expr.t =
  match e with
  | Stag.Expr.Let *(binder, ips, ps, ann, rhs, body) ->
    Stag.Expr.Let
      (Ptr.make
         ( binder
         , ips
         , ps
         , ann
         , Stag.Expr.apply (Stag.Expr.var "Int.add") [rhs; Stag.Expr.int 1]
         , body ))
  | _ -> e

let v =
  .~(let%apply.wrap_add_one n = 41 in
     Stag.Expr.int n)

let out = print_int v
|}
  in
  check_both ~run:true in_splice;
  print_endline "-- let%apply with user [%expect] inside let%expect_test --";
  let expect_ok =
    {stag|
let opt_bind (e : Stag.Expr.t) : Stag.Expr.t =
  match e with
  | Stag.Expr.Let *(binder, _, _, _, rhs, body) ->
    Stag.Expr.Match
      (Ptr.make
         ( rhs
         , [ (Stag.Pattern.construct "None" [], Stag.Expr.construct "None" [])
           ; (Stag.Pattern.construct "Some" [Stag.Pattern.Var binder], body)
           ] ))
  | _ -> e

let%expect_test "user expect inside let%apply" =
  let _ : option[unit] =
    let%apply.opt_bind x = Some 42 in
    print_int x;
    [%expect {| 42 |}];
    Some ()
  in
  ()
|stag}
  in
  check ~run:true expect_ok;
  print_endline "-- synthesized [%expect] inside let%apply still rejected --";
  let expect_synth =
    {|
let synth_expect (_ : Stag.Expr.t) : Stag.Expr.t =
  Stag.Expr.Expect "hi"

let%expect_test "synth expect" =
  let%apply.synth_expect x = 1 in
  x
|}
  in
  check expect_synth;
  print_endline "-- let%apply with ill-typed macro expr does not crash --";
  let bad_macro_expr =
    {|
let f (_ : unit) =
  let%apply.(Int.add 1 "bad") x = 1 in
  x
|}
  in
  check bad_macro_expr;
  print_endline "-- let%apply inside quote in functor with implicit --";
  let functor_quote_implicit =
    {|
module type Num = sig
  val k : int
end

let add_k {N : Num} (e : Stag.Expr.t) : Stag.Expr.t =
  match e with
  | Stag.Expr.Let *(binder, ips, ps, ann, rhs, body) ->
    Stag.Expr.Let
      (Ptr.make
         ( binder
         , ips
         , ps
         , ann
         , Stag.Expr.apply (Stag.Expr.var "Int.add") [rhs; Stag.Expr.int N.k]
         , body ))
  | _ -> e

implicit module N1 : Num = struct
  let k = 10
end

module F (X : Num) = struct
  let make (_ : unit) =
    .< let%apply.add_k y = 5 in y >.
end

module FA = F (N1)
let out = print_int (Stag.Code.run (FA.make ()))
|}
  in
  check_both ~run:true functor_quote_implicit;
  [%expect
    {xxx|
    -- let%apply inside compile-time splice --
    module A : sig
      val wrap_add_one : Stag.Expr.t -> Stag.Expr.t
      val v : int
      val out : unit
    end
    --- output ---
    42-- runtime_eval --
    module A : sig
      val wrap_add_one : Stag.Expr.t -> Stag.Expr.t
      val v : int
      val out : unit
    end
    --- output ---
    42-- let%apply with user [%expect] inside let%expect_test --
    module A : sig
      val opt_bind : Stag.Expr.t -> Stag.Expr.t
    end
    --- output ---
    -- synthesized [%expect] inside let%apply still rejected --
    File "a.stag", lines 6-7, characters 2-3:
    6 |   let%apply.synth_expect x = 1 in
    7 |   x
    Error: In the expression this splice gave: A splice of syntax can't give an [%expect]: its expected output is generated, so it could not be corrected
    Note: The splice gave the expression:
      [%expect {|hi|}]
    -- let%apply with ill-typed macro expr does not crash --
    File "a.stag", line 3, characters 13-28:
    3 |   let%apply.(Int.add 1 "bad") x = 1 in
                     ^^^^^^^^^^^^^^^
    Error: This expression has type int but an expression was expected of type Stag.Expr.t -> Stag.Expr.t
    File "a.stag", line 3, characters 23-28:
    3 |   let%apply.(Int.add 1 "bad") x = 1 in
                               ^^^^^
    Error: This expression has type string but an expression was expected of type int
    -- let%apply inside quote in functor with implicit --
    module A : sig
      module type Num = sig
        val k : int
      end
      val add_k : {N : Num} -> Stag.Expr.t -> Stag.Expr.t
      implicit module N1 : Num
      module F (X : sig
        val k : int
      end) : sig
        val make : unit -> <int>{..'a}
      end
      module FA = F(N1)
      val out : unit
    end
    --- output ---
    15-- runtime_eval --
    module A : sig
      module type Num = sig
        val k : int
      end
      val add_k : {N : Num} -> Stag.Expr.t -> Stag.Expr.t
      implicit module N1 : Num
      module F (X : sig
        val k : int
      end) : sig
        val make : unit -> <int>{..'a}
      end
      module FA = F(N1)
      val out : unit
    end
    --- output ---
    15
    |xxx}]
;;

let%expect_test "include%inline with attr under default %apply and \
                 chained/root macro syntax"
  =
  print_endline "-- include%inline under default %apply --";
  let inline_default =
    {|
let id_top (tl : Stag.Toplevel.t) : list[Stag.Toplevel.t] = [tl]

let gen (_ : unit) : list[Stag.Toplevel.t] =
  [Stag.Toplevel.let_ "v" [] (Stag.Expr.int 7)]

default %apply.id_top
include%inline .~(gen ())
  let v = 7
end%inline [@@warning "-unused-arm"]

let out = print_int v
|}
  in
  check ~run:true inline_default;
  print_endline "-- chained %apply and root macro path --";
  let chained_and_root =
    {|
module M = struct
  let mark_outer (tl : Stag.Toplevel.t) : list[Stag.Toplevel.t] =
    [tl; Stag.Toplevel.let_ "outer_ran" [] (Stag.Expr.int 1)]

  let add1 (tl : Stag.Toplevel.t) : list[Stag.Toplevel.t] =
    match tl with
    | Stag.Toplevel.Let (name, ips, ps, ann, body) ->
      [Stag.Toplevel.Let
         ( name
         , ips
         , ps
         , ann
         , Stag.Expr.apply (Stag.Expr.var "Int.add") [body; Stag.Expr.int 1] )]
    | _ -> [tl]
end

let%apply..A.M.mark_outer%apply.M.add1 total = 40
let out = print_int (Int.add total outer_ran)
|}
  in
  check_both ~run:true chained_and_root;
  [%expect
    {|
    -- include%inline under default %apply --
    module A : sig
      val id_top : Stag.Toplevel.t -> list[Stag.Toplevel.t]
      val gen : unit -> list[Stag.Toplevel.t]
      val v : int
      val out : unit
    end
    --- output ---
    7-- chained %apply and root macro path --
    module A : sig
      module M : sig
        val mark_outer : Stag.Toplevel.t -> list[Stag.Toplevel.t]
        val add1 : Stag.Toplevel.t -> list[Stag.Toplevel.t]
      end
      val total : int
      val outer_ran : int
      val out : unit
    end
    --- output ---
    42-- runtime_eval --
    module A : sig
      module M : sig
        val mark_outer : Stag.Toplevel.t -> list[Stag.Toplevel.t]
        val add1 : Stag.Toplevel.t -> list[Stag.Toplevel.t]
      end
      val total : int
      val outer_ran : int
      val out : unit
    end
    --- output ---
    42
    |}]
;;

let%expect_test "Relocate.Preserve does not steal nested module locations and \
                 failed default %apply keeps later items"
  =
  print_endline "-- Relocate.Preserve top-level isolation --";
  let relocate_iso =
    {|
let emit_top_x (tl : Stag.Toplevel.t) : list[Stag.Toplevel.t] =
  [ tl
  ; Stag.Toplevel.let_ "x" [] (Stag.Expr.int 10)
  ; Stag.Toplevel.let_ "x" [] (Stag.Expr.int 20)
  ]

module%apply.emit_top_x Inner = struct
  let x = 1
end
|}
  in
  check relocate_iso;
  print_endline "-- failed default %apply leaves subsequent items intact --";
  let bad_default =
    {|
default %apply.nonexistent_macro
let x = 42
let y = Int.add x 1
|}
  in
  check bad_default;
  [%expect
    {|
    -- Relocate.Preserve top-level isolation --
    File "a.stag", lines 8-10, characters 0-3:
     8 | module%apply.emit_top_x Inner = struct
     9 |   let x = 1
    10 | end
    Error: The value A.x is defined more than once in this module
    -- failed default %apply leaves subsequent items intact --
    File "a.stag", line 2, characters 15-32:
    2 | default %apply.nonexistent_macro
                       ^^^^^^^^^^^^^^^^^
    Error: Unbound value nonexistent_macro
    |}]
;;

let%expect_test "Core.Sexp.derive_decl and Stag.Sig.modality" =
  let src =
    {|
type%apply.Core.Sexp.derive_decl color = Red | Green | Blue
type%apply.Core.Sexp.derive_decl pair_box['a] = { tag : string; value : 'a }

module S : sig
  default %apply.(Stag.Sig.modality ["portable"; "static"])
  val x : string
  val y : string @@ const
end = struct
  let x @ portable = "hi-"
  let y = "ok"
end

let _ =
  print_endline (Core.Sexp.to_string (sexp_of_color Green));
  let b = { tag = "hi"; value = Red } in
  let s = sexp_of_pair_box b in
  print_endline (Core.Sexp.to_string s);
  let p @ portable = S.x in
  let c @ const = S.y in
  print_endline (String.append p c)
|}
  in
  check_both ~run:true src;
  [%expect
    {|
    module A : sig
      type color = Red | Green | Blue
      implicit module Sexp_color : Core.Sexp.Sexp with type t = color
      val sexp_of_color : color -> Core.Sexp.sexp
      val color_of_sexp_exn : Core.Sexp.sexp -> color
      val color_of_sexp : Core.Sexp.sexp -> result[color, Core.Sexp.Of_sexp_error.t]
      type pair_box['a] = { tag : string; value : 'a }
      implicit module Sexp_pair_box {P_a : Core.Sexp.Sexp} : Core.Sexp.Sexp with type t = pair_box[P_a.t]
      val sexp_of_pair_box : {P_a : Core.Sexp.Sexp} -> pair_box[P_a.t] -> Core.Sexp.sexp
      val pair_box_of_sexp_exn : {P_a : Core.Sexp.Sexp} -> Core.Sexp.t -> pair_box[P_a.t]
      val pair_box_of_sexp : {P_a : Core.Sexp.Sexp} -> Core.Sexp.t -> result[pair_box[P_a.t], Core.Sexp.Of_sexp_error.t]
      module S : sig
        val x : string
        val y : string
      end
      val _ : unit
    end
    --- output ---
    Green
    ((tag hi)(value Red))
    hi-ok
    -- runtime_eval --
    module A : sig
      type color = Red | Green | Blue
      implicit module Sexp_color : Core.Sexp.Sexp with type t = color
      val sexp_of_color : color -> Core.Sexp.sexp
      val color_of_sexp_exn : Core.Sexp.sexp -> color
      val color_of_sexp : Core.Sexp.sexp -> result[color, Core.Sexp.Of_sexp_error.t]
      type pair_box['a] = { tag : string; value : 'a }
      implicit module Sexp_pair_box {P_a : Core.Sexp.Sexp} : Core.Sexp.Sexp with type t = pair_box[P_a.t]
      val sexp_of_pair_box : {P_a : Core.Sexp.Sexp} -> pair_box[P_a.t] -> Core.Sexp.sexp
      val pair_box_of_sexp_exn : {P_a : Core.Sexp.Sexp} -> Core.Sexp.t -> pair_box[P_a.t]
      val pair_box_of_sexp : {P_a : Core.Sexp.Sexp} -> Core.Sexp.t -> result[pair_box[P_a.t], Core.Sexp.Of_sexp_error.t]
      module S : sig
        val x : string
        val y : string
      end
      val _ : unit
    end
    --- output ---
    Green
    ((tag hi)(value Red))
    hi-ok
    |}]
;;

let%expect_test "Core.Sexp.derive_decl handles type nonrec, Stag.Sig.modality \
                 [] is a no-op, and misplaced Moded is rejected"
  =
  let src =
    {|
type t = int

module Boxed = struct
  type%apply.Core.Sexp.derive_decl nonrec t = { x : t; y : string }
end

module Empty_mod : sig
  default %apply.(Stag.Sig.modality [])
  val a : int
  default %apply.(Stag.Sig.default_modality (Stag.Mode_expr.Atoms []))
  val b : string
end = struct
  let a = 1
  let b = "ok"
end

let _ =
  let v : Boxed.t = { x = Empty_mod.a; y = Empty_mod.b } in
  print_endline (Core.Sexp.to_string (Boxed.sexp_of_t v))
|}
  in
  check_both ~run:true src;
  print_endline "-- misplaced Moded on Implicit_arrow codomain --";
  check
    {|
module type S = sig
  type t
end

module type Bad = sig
  val f : {A : S} -> int @ local
end
|};
  [%expect
    {|
    module A : sig
      type t = int
      module Boxed : sig
        type t = { x : A.t; y : string }
        implicit module Sexp_t : Core.Sexp.Sexp with type t = t
        val sexp_of_t : t -> Core.Sexp.sexp
        val t_of_sexp_exn : Core.Sexp.sexp -> t
        val t_of_sexp : Core.Sexp.sexp -> result[t, Core.Sexp.Of_sexp_error.t]
      end
      module Empty_mod : sig
        val a : int
        val b : string
      end
      val _ : unit
    end
    --- output ---
    ((x 1)(y ok))
    -- runtime_eval --
    module A : sig
      type t = int
      module Boxed : sig
        type t = { x : A.t; y : string }
        implicit module Sexp_t : Core.Sexp.Sexp with type t = t
        val sexp_of_t : t -> Core.Sexp.sexp
        val t_of_sexp_exn : Core.Sexp.sexp -> t
        val t_of_sexp : Core.Sexp.sexp -> result[t, Core.Sexp.Of_sexp_error.t]
      end
      module Empty_mod : sig
        val a : int
        val b : string
      end
      val _ : unit
    end
    --- output ---
    ((x 1)(y ok))
    -- misplaced Moded on Implicit_arrow codomain --
    File "a.stag", line 7, characters 27-32:
    7 |   val f : {A : S} -> int @ local
                                   ^^^^^
    Error: This mode is invalid: a mode is only written on a function type's argument or result, a code type's value, or a context entry
    |}]
;;
