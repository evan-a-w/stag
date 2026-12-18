open! Import

let parse source =
  match Parser.program ~file:"t.stag" source with
  | Ok program -> program
  | Error error -> raise_s [%sexp (error : Parser.Error.t)]
;;

let print_error error = print_endline (Error.to_string_hum error)

let prelude_signature =
  lazy
    (let stamps = Stamp_counter.create () in
     Typecheck.prelude_signature
       (Typecheck.create
          ~stamps
          ~interpreter:(Interpreter.create Treewalk.interpreter ~stamps)
          ()))
;;

let%expect_test "the prelude's signature" =
  print_string
    (Signature.to_string_hum ~of_prelude:true (Lazy.force prelude_signature));
  [%expect
    {|
    type box['a]
    type offset['a, 'b, 'm0 : mode]
    type list['a] = Nil | Cons of box['a * list['a]]
    type option['a] = None | Some of 'a
    type result['a, 'b] = Ok of 'a | Error of 'b
    type never = |
    type step['a, 'b] = Yield of 'a | Return of 'b
    val absurd : never -> 'a
    module type Free = sig
      type t
      val free : t @ local -> unit
    end
    module type Copy = sig
      type t
      val free : t @ local -> unit
      val copy : t -> t
    end
    val free : {F : Free} -> F.t @ local -> unit
    val copy : {C : Copy} -> C.t -> C.t
    module type Eq = sig
      type t
      val equal : t @ local read_only -> @(local writable) t @ local read_only -> bool
    end
    module type Ord = sig
      type t
      val equal : t @ local read_only -> @(local writable) t @ local read_only -> bool
      val compare : t @ local read_only -> @(local writable) t @ local read_only -> int
    end
    module type Hash = sig
      type t
      val equal : t @ local read_only -> @(local writable) t @ local read_only -> bool
      val hash : t @ local read_only -> int
    end
    module type Show = sig
      type t
      val show : t @ local read_only -> string
    end
    val equal : {E : Eq} -> E.t @ local read_only -> E.t @ local read_only -> bool
    val compare : {O : Ord} -> O.t @ local read_only -> O.t @ local read_only -> int
    val hash : {H : Hash} -> H.t @ local read_only -> int
    val show : {S : Show} -> S.t @ local read_only -> string
    exception Division_by_zero
    exception Invalid_argument of string
    exception Failure of string
    exception Sys_error of string
    exception Coroutine_done
    exception Coroutine_running
    val raise : exn -> 'a
    val resume_frame : ptr[('a =['b]=> 'd)['c]] @ local -> 'a -> step['b, 'd] with 'c : unsized
    val call_unboxed_closure : ptr[('a =['b]=> never)['c]] @ local -> 'a -> 'b with 'c : unsized
    module type Coroutine = sig
      type t : unsized
      type arg
      type yield
      type ret
      val resume : ptr[t] @ local -> @(local) arg -> step[yield, ret]
    end
    implicit module Coroutine_frame ['a, 'b, 'c, 'd] : Coroutine with type t = ('a =['b]=> 'c)['d] with type arg = 'a with type yield = 'b with type ret = 'c
    val resume : {C : Coroutine} -> ptr[C.t] @ local -> C.arg -> step[C.yield, C.ret]
    module type Fn = sig
      type t : unsized
      type arg
      type ret
      val call : ptr[t] @ local read_only -> @(local writable) arg -> ret
    end
    module type Fn_mut = sig
      type t : unsized
      type arg
      type ret
      val call : ptr[t] @ local -> @(local) arg -> ret
    end
    val call : {F : Fn_mut} -> ptr[F.t] @ local -> F.arg -> F.ret
    val call_read_only : {F : Fn} -> ptr[F.t] @ local read_only -> F.arg -> F.ret
    implicit module Arrow_fn ['a, 'b] : Fn with type t = 'a -> 'b with type arg = 'a with type ret = 'b
    implicit module Unboxed_closure_fn_mut ['a, 'b, 'c] : Fn_mut with type t = ('a =['b]=> never)['c] with type arg = 'a with type ret = 'b
    implicit module Fn_mut_of_fn {F : Fn} : Fn_mut with type t = F.t with type arg = F.arg with type ret = F.ret [@@implicit.fallback]
    implicit module Fn_mut_of_coroutine {C : Coroutine} : Fn_mut with type t = C.t with type arg = C.arg with type ret = step[C.yield, C.ret] [@@implicit.fallback]
    val exit : int -> 'a
    module Sys : sig
      val opaque_identity : 'a -> 'a
    end
    module Unsafe : sig
      val assume_global : 'a @ local -> 'a
      val transmute : 'a -> 'b
      module Int : sig
        val lsl : int -> int -> int
        val lsr : int -> int -> int
        val asr : int -> int -> int
        val udiv : int -> int -> int
        val urem : int -> int -> int
        val sdiv : int -> int -> int
        val srem : int -> int -> int
      end
      module Raw_ptr : sig
        type t
        val of_int : int -> t
        val to_int : t -> int
        val null : t
        val is_null : t -> bool
        val equal : t -> t -> bool
        val lt : t -> t -> bool
        val le : t -> t -> bool
        val add : t -> int -> t
        val sub : t -> t -> int
        val load_u8 : t -> int -> int
        val store_u8 : t -> int -> int -> unit
        val load_u16 : t -> int -> int
        val store_u16 : t -> int -> int -> unit
        val load_u32 : t -> int -> int
        val store_u32 : t -> int -> int -> unit
        val load_i64 : t -> int -> int
        val store_i64 : t -> int -> int -> unit
        val load_ptr : t -> int -> t
        val store_ptr : t -> int -> t -> unit
        val memcpy : t -> t -> int -> unit
        val memzero : t -> int -> unit
        val static_buf : int -> t
      end
    end
    module C : sig
      type int8
      type int16
      type int32
      type int64
      type uint8
      type uint16
      type uint32
      type uint64
      type int
      type uint
      type long
      type ulong
      type size_t
      type ptr = Unsafe.Raw_ptr.t
    end
    module Ptr : sig
      val make : 'a -> ptr['a]
      val at : ptr['a] -> offset['a, 'b] -> ptr['b] with 'a : unsized and 'b : unsized
      module Shallow : sig
        implicit module Copy ['a, 'm0 : mode] : Copy with type t = ptr['a]
      end
      module Deep : sig
        implicit module Free {E : Free} : Free with type t = ptr[E.t]
        implicit module Copy {E : Copy} : Copy with type t = ptr[E.t]
      end
    end
    module Shared : sig
      type t['a] = { ptr : ptr['a] }
      val make : 'a -> t['a]
      val of_ptr : ptr['a] -> t['a]
      val to_ptr : t['a] -> ptr['a]
      val get : t['a] @ local -> 'a
      val set : t['a] @ local -> 'a -> unit
      implicit module Copy ['a] : Copy with type t = t['a]
    end
    module Owned : sig
      type t['a] = { ptr : ptr['a] }
      val make : 'a -> t['a]
      val of_ptr : ptr['a] -> t['a]
      val to_ptr : t['a] -> ptr['a]
      val get : t['a] @ local -> 'a
      val set : t['a] @ local -> 'a -> unit
      implicit module Free {E : Free} : Free with type t = t[E.t]
      implicit module Copy {E : Copy} : Copy with type t = t[E.t]
    end
    module Offset : sig
      val compose : offset['a, 'b] -> offset['b, 'c] -> offset['a, 'c] with 'a : unsized and 'b : unsized and 'c : unsized
    end
    module Box : sig
      val make : 'a -> box['a]
      val at : box['a] -> offset['a, 'b] -> box['b] with 'a : unsized and 'b : unsized
      module Deep : sig
        implicit module Free {E : Free} : Free with type t = box[E.t]
        implicit module Copy {E : Copy} : Copy with type t = box[E.t]
      end
      implicit module Eq {E : Eq} : Eq with type t = box[E.t]
      implicit module Ord {O : Ord} : Ord with type t = box[O.t]
      implicit module Show {S : Show} : Show with type t = box[S.t]
    end
    module Array : sig
      val length : array['a] @ local external read_only -> int
      val capacity : array['a] @ local external read_only -> int
      val get : array['a] -> int @ local -> 'a
      val set : array['a] -> int @ local -> ('a -> unit) @ global
      val make : int @ local -> ('a -> array['a]) @ global
      val push : array['a] -> 'a -> unit
      val pop : array['a] @ local external -> option['a]
      val clear : array['a] @ local external -> unit
      val copy : array['a] -> array['a]
      val empty : unit -> array['a]
      val init : int -> (int -> 'a) -> array['a]
      val of_list : list['a] -> array['a]
      val to_list : array['a] @ local -> list['a]
      val iter : ('a -> 'b) -> array['a] @ local -> unit
      val map : ('a -> 'b) -> array['a] @ local -> array['b]
      val fold_left : ('a -> 'b -> 'a) -> 'a -> array['b] @ local -> 'a
      implicit module Free {E : Free} : Free with type t = array[E.t]
      implicit module Copy {E : Copy} : Copy with type t = array[E.t]
      implicit module Eq {E : Eq} : Eq with type t = array[E.t]
      implicit module Ord {O : Ord} : Ord with type t = array[O.t]
      implicit module Show {S : Show} : Show with type t = array[S.t]
    end
    implicit module Unit_ord : Ord with type t = unit
    implicit module Unit_show : Show with type t = unit
    implicit module Bool_ord : Ord with type t = bool
    implicit module Bool_show : Show with type t = bool
    implicit module Char_ord : Ord with type t = char
    implicit module Char_show : Show with type t = char
    implicit module Int_ord : Ord with type t = int
    implicit module Int_show : Show with type t = int
    implicit module String_ord : Ord with type t = string
    implicit module String_show : Show with type t = string
    val hash_combine : int -> int -> int
    implicit module Unit_eq : Eq with type t = unit
    implicit module Unit_hash : Hash with type t = unit
    implicit module Int_eq : Eq with type t = int
    implicit module Int_hash : Hash with type t = int
    implicit module Bool_eq : Eq with type t = bool
    implicit module Bool_hash : Hash with type t = bool
    implicit module Char_eq : Eq with type t = char
    implicit module Char_hash : Hash with type t = char
    implicit module String_eq : Eq with type t = string
    implicit module String_hash : Hash with type t = string
    implicit module Option_free {E : Free} : Free with type t = option[E.t]
    implicit module Option_copy {E : Copy} : Copy with type t = option[E.t]
    implicit module Option_eq {E : Eq} : Eq with type t = option[E.t]
    implicit module Option_ord {O : Ord} : Ord with type t = option[O.t]
    implicit module Option_show {S : Show} : Show with type t = option[S.t]
    implicit module List_free {E : Free} : Free with type t = list[E.t]
    implicit module List_copy {E : Copy} : Copy with type t = list[E.t]
    implicit module List_eq {E : Eq} : Eq with type t = list[E.t]
    implicit module List_ord {O : Ord} : Ord with type t = list[O.t]
    implicit module List_show {S : Show} : Show with type t = list[S.t]
    implicit module Result_free {A : Free} {E : Free} : Free with type t = result[A.t, E.t]
    implicit module Result_copy {A : Copy} {E : Copy} : Copy with type t = result[A.t, E.t]
    implicit module Result_eq {A : Eq} {E : Eq} : Eq with type t = result[A.t, E.t]
    implicit module Result_ord {A : Ord} {E : Ord} : Ord with type t = result[A.t, E.t]
    implicit module Result_show {A : Show} {E : Show} : Show with type t = result[A.t, E.t]
    implicit module Pair_eq {A : Eq} {B : Eq} : Eq with type t = A.t * B.t
    implicit module Pair_ord {A : Ord} {B : Ord} : Ord with type t = A.t * B.t
    implicit module Pair_show {A : Show} {B : Show} : Show with type t = A.t * B.t
    implicit module Triple_eq {A : Eq} {B : Eq} {C : Eq} : Eq with type t = A.t * B.t * C.t
    implicit module Triple_ord {A : Ord} {B : Ord} {C : Ord} : Ord with type t = A.t * B.t * C.t
    implicit module Pair_hash {A : Hash} {B : Hash} : Hash with type t = A.t * B.t
    implicit module Triple_hash {A : Hash} {B : Hash} {C : Hash} : Hash with type t = A.t * B.t * C.t
    implicit module Option_hash {E : Hash} : Hash with type t = option[E.t]
    implicit module Result_hash {A : Hash} {E : Hash} : Hash with type t = result[A.t, E.t]
    implicit module List_hash {E : Hash} : Hash with type t = list[E.t]
    implicit module Triple_show {A : Show} {B : Show} {C : Show} : Show with type t = A.t * B.t * C.t
    module Stag : sig
      val map : ('a -> 'b) -> list['a] -> list['b]
      val append : list['a] -> list['a] -> list['a]
      module Type_ref : sig
        type t
        val name : t -> string
        module Path : sig
          type t = Program of list[string] | Prelude of list[string]
        end
        val path : t -> Path.t
      end
      module Constructor_ref : sig
        type t
        val name : t -> string
      end
      module Field_ref : sig
        type t
        val name : t -> string
      end
      module Value_ref : sig
        type t
        val name : t -> string
      end
      module Module_ref : sig
        type t
      end
      module Sealed_expr : sig
        type t
      end
      module Path : sig
        type t['a] = Name of string | Ref of 'a
      end
      module Internal : sig
        val constructor : <'a>{..'b} -> Path.t[Constructor_ref.t]
        val cons : Path.t[Constructor_ref.t]
        val nil : Path.t[Constructor_ref.t]
        val box_make : Path.t[Value_ref.t]
      end
      module Lit : sig
        type t = Int of int | Bool of bool | String of string | Char of char | Unit
      end
      module Mode_expr : sig
        module Axis : sig
          type t = Stage | Provenance | Locality | Access
        end
        module Atom : sig
          type t = Const | Portable | Nonportable | Static | Gc | External | Global | Regional | Local | Writable | Read_only
          val of_string : string -> t
        end
        module Var_name : sig
          type t = Named of string | Anonymous
        end
        module Bound : sig
          type t = At_most of list[Atom.t] | At_least of list[Atom.t]
        end
        module Var_bound : sig
          module Target : sig
            type t = Atoms of list[Atom.t] | Var of Var_name.t | Axis of Axis.t * list[Var_name.t]
          end
          type t = At_most of Target.t | At_least of Target.t
        end
        type t = Var of Var_name.t | Var_bounded of Var_name.t * list[Var_bound.t] | Atoms of list[Atom.t] | Var_at of Atom.t * Var_name.t | Meet_vars of Var_name.t * Var_name.t | Exclave of ptr[t] | Bounded of ptr[option[t] * list[Bound.t]]
        module Term : sig
          type t = Mode of Mode_expr.t | Axis of Axis.t * Mode_expr.t | Axis_join of Axis.t * list[Mode_expr.t] | Meet of ptr[t * Atom.t] | Meet_terms of ptr[t * t] | Release of ptr[t] | Static_if_const of ptr[t] | Const_if_static of ptr[t]
        end
        module Layout_var : sig
          type t = Ty of string | Row of string
        end
        module Constraint : sig
          type t = Submode of ptr[Term.t * Term.t] | Pointer_free of Layout_var.t | Unsized of Layout_var.t | Row_implicit of string * string
        end
      end
      module Type_expr : sig
        type t = Var of string | Wildcard | Con of Path.t[Type_ref.t] * list[Arg.t] | Arrow of ptr[t * t] | Implicit_arrow of ptr[string * Module_type.t * t] | Tuple of list[t] | Code of ptr[{`context : Row.t; `inner : t}] | Record of Row.t | Variant of Row.t | Mut of ptr[t] | Immut of ptr[t] | Maybe_mut of ptr[string * t] | Maybe_present of ptr[string * t] | Recursive of ptr[t * string] | Splice of ptr[Expr.t] | Moded of ptr[t * Mode_expr.t] | Write_mode of ptr[t * Mode_expr.t] | Constrained of ptr[t * list[Mode_expr.Constraint.t]] | Modality of ptr[t * Mode_expr.t] | Curried_arrow of ptr[t * Mode_expr.t * t] | Bounded of ptr[t * list[Bound.t]] | Package of Module_type.t | Coroutine of ptr[{`arg : t; `frame : option[Frame.t]; `ret : t; `yield : t}] | Unboxed_arrow of ptr[{`arg : t; `frame : option[Frame.t]; `ret : t}]
        module Frame_ability : sig
          type t = Opaque | Free | Copy
        end
        module Frame : sig
          type t = Wildcard of Frame_ability.t | Type of Type_expr.t
        end
        module Row : sig
          type t = Empty | Extend of ptr[string * Type_expr.t * t] | Absent of ptr[string * t] | Var of string
        end
        module Bound_lock : sig
          type t = Closure of option[Mode_expr.t] | Region | Exclave
        end
        module Bound : sig
          type t = Row_bound of {`except : list[string]; `locks : list[Bound_lock.t]; `lower : Row.t; `upper : Row.t} | Presence_bound of {`lower : string; `upper : string} | Equal of {`guard : option[string]; `left : Type_expr.t; `right : Type_expr.t} | Assign of {`guard : option[string]; `inner : Mode_expr.t; `locks : list[Bound_lock.t]; `name : string; `outer : Mode_expr.t; `ty : Type_expr.t}
        end
        module Arg : sig
          type t = Ty of Type_expr.t | Row of Row.t | Mode of Mode_expr.t
        end
        val con : string -> list[t] -> t
        val tuple : list[t] -> t
      end
      module Type_decl : sig
        module Param : sig
          type t = Ty of string | Unsized_ty of string | Row of string | Mode of string
        end
        module Kind : sig
          type t = Variant of list[string * list[Type_expr.t]] | Record of list[string * Type_expr.t] | Alias of Type_expr.t | Abstract | Abstract_unsized | Splice of Expr.t
        end
        type t = {`kind : Kind.t; `name : string; `params : list[Param.t]}
      end
      module Annot : sig
        type t = {`mode : option[Mode_expr.t]; `ty : option[Type_expr.t]}
        val none : t
        val ty : Type_expr.t -> t
      end
      module Binding : sig
        type t = string * Annot.t
      end
      module Implicit_param : sig
        type t = string * Module_type.t
      end
      module Macro : sig
        type t = Path of Path.t[Value_ref.t] | Expr of Expr.t
      end
      module Module_type : sig
        module Constraint : sig
          type t = With_type of list[string] * Type_decl.t | With_module of string * Path.t[Module_ref.t]
        end
        module Item : sig
          type t = Type of Type_decl.t | Val of {`mut_ : bool; `name : string; `ty : Type_expr.t} | Exception of string * list[Type_expr.t] | Module of string * Module_type.t | Module_alias of string * Path.t[Module_ref.t] | Implicit_module of {`fallback : bool; `implicit_params : list[Implicit_param.t]; `mty : Module_type.t; `name : string; `type_params : list[Type_decl.Param.t]} | Module_type of string * Module_type.t | Include of Module_type.t | Include_splice of Expr.t | Apply of ptr[Macro.t * t] | Include_apply of Macro.t * list[t] | Default_apply of Macro.t | Apply_rest of Macro.t
        end
        type t = Path of string | Sig of list[Item.t] | With of ptr[t * Constraint.t] | Functor of ptr[string * t * t]
      end
      module Sig_item = Module_type.Item
      module Sig : sig
        val concat_map : ('a -> list['b]) -> list['a] -> list['b]
        val id : Module_type.Item.t -> list[Module_type.Item.t]
        val default_modality : Mode_expr.t -> Module_type.Item.t -> list[Module_type.Item.t]
        val modality : list[string] -> Module_type.Item.t -> list[Module_type.Item.t]
        val const_vals : Module_type.Item.t -> list[Module_type.Item.t]
        val and_then : ('a -> list['b]) -> ('b -> list['c]) -> 'a -> list['c]
      end
      module Module_expr : sig
        type t = Struct of list[Toplevel.t] | Path of Path.t[Module_ref.t] | Apply of ptr[t * t] | Unpack of ptr[Expr.t * option[Module_type.t]] | Constrained of ptr[t * Module_type.t]
      end
      module Module_arg : sig
        type t = Arg_path of Path.t[Module_ref.t] | Arg_struct of list[Toplevel.t]
      end
      module Implicit_module_rhs : sig
        type t = Implicit_struct of list[Toplevel.t] | Implicit_alias of Path.t[Module_ref.t] | Implicit_apply of {`args : list[Module_arg.t]; `functor_ : Path.t[Module_ref.t]}
      end
      module Attribute : sig
        type t = {`name : string; `payload : option[string]}
      end
      module Pattern : sig
        module Rest : sig
          type t = Closed | Open | Bind of string
        end
        type t = Any | Var of string | Lit of Lit.t | Tuple of list[t] | Array of {`items : list[t]; `open_ : bool} | Construct of Path.t[Constructor_ref.t] * list[t] | Record of list[Path.t[Field_ref.t] * t] | Deref of ptr[t] | Poly_variant of ptr[string * option[t]] | Poly_record of {`fields : list[string * t]; `rest : Rest.t} | Exception of ptr[t] | Or of ptr[t * t]
        val construct : string -> list[t] -> t
        val list : list[t] -> t
        val tuple : list[t] -> t
      end
      module Offset_step : sig
        type t = Field of Path.t[Field_ref.t] | Poly_field of string
      end
      module Expr : sig
        type t = Lit of Lit.t | Var of Path.t[Value_ref.t] * Annot.t | App of ptr[t * t] | Implicit_app of ptr[t * Path.t[Module_ref.t]] | Let of ptr[string * list[Implicit_param.t] * list[Binding.t] * {`mode : option[Mode_expr.t]; `ty : option[Type_expr.t]} * t * t] | Let_nonrec of ptr[string * list[string * Module_type.t] * list[string * {`mode : option[Mode_expr.t]; `ty : option[Type_expr.t]}] * {`mode : option[Mode_expr.t]; `ty : option[Type_expr.t]} * t * t] | Seq of ptr[t * t] | Let_mut of ptr[string * {`mode : option[Mode_expr.t]; `ty : option[Type_expr.t]} * t * t] | Assign of ptr[Path.t[Value_ref.t] * t] | Store of ptr[t * t] | Fun of ptr[list[string * Module_type.t] * list[string * {`mode : option[Mode_expr.t]; `ty : option[Type_expr.t]}] * t] | Splice of ptr[{`expr : t; `subs : option[list[string * option[t]]]}] | Quote of ptr[t] | Tuple of list[t] | Array of list[t] | Index of ptr[t * t] | Index_set of ptr[t * t * t] | Deref of ptr[t] | Construct of Path.t[Constructor_ref.t] * list[t] | Record of list[Path.t[Field_ref.t] * t] | Field of ptr[t * Path.t[Field_ref.t]] | Record_update of ptr[t * list[Path.t[Field_ref.t] * t]] | Type of Type_expr.t | Match of ptr[t * list[Pattern.t * t]] | Poly_record of list[string * t] | Poly_field of ptr[t * string] | Poly_extend of ptr[list[string * t] * t] | Poly_restrict of ptr[t * string] | Poly_update of ptr[t * list[string * t]] | Poly_variant of ptr[string * option[t]] | Expect of string | Struct_quote of list[Toplevel.t] | Stack of ptr[t] | Exclave of ptr[t] | Region of ptr[t] | Nontail of ptr[t] | Annotated of ptr[t * {`mode : option[Mode_expr.t]; `ty : option[Type_expr.t]}] | Forget of ptr[list[string] * t] | Attributed of ptr[t * Attribute.t] | Addr of ptr[t] | Offset of list[Offset_step.t] | At_offset of ptr[t * t] | Let_module of ptr[{`body : t; `implicit_ : bool; `mod_expr : Module_expr.t; `mty : option[Module_type.t]; `name : string}] | Sealed of Sealed_expr.t | Apply_macro of ptr[Macro.t * t] | Coroutine of ptr[{`arg : Pattern.t; `arg_annot : {`mode : option[Mode_expr.t]; `ty : option[Type_expr.t]}; `body : t; `ret_annot : option[Type_expr.t]; `unboxed_closure : bool}] | Yield of ptr[t] | Yield_from of ptr[t * t]
        val var : string -> t
        val construct : string -> list[t] -> t
        val int : int -> t
        val string : string -> t
        val fun_ : list[string] -> t -> t
        val match_ : t -> list[Pattern.t * t] -> t
        val list : list[t] -> t
        val apply : t -> list[t] -> t
        val tuple : list[t] -> t
        val let_ : string -> list[string] -> t -> t -> t
      end
      module Toplevel : sig
        type t = Let of string * list[Implicit_param.t] * list[Binding.t] * {`mode : option[Mode_expr.t]; `ty : option[Type_expr.t]} * Expr.t | Let_nonrec of string * list[string * Module_type.t] * list[string * Annot.t] * {`mode : option[Mode_expr.t]; `ty : option[Type_expr.t]} * Expr.t | Let_mut of string * {`mode : option[Mode_expr.t]; `ty : option[Type_expr.t]} * Expr.t | Type of Type_decl.t | Type_nonrec of {`kind : Type_decl.Kind.t; `name : string; `params : list[Type_decl.Param.t]} | Exception of string * list[Type_expr.t] | External of {`name : string; `symbol : string; `ty : Type_expr.t} | Module of string * list[t] | Sealed_module of string * Module_type.t * list[t] | Module_alias of string * option[Module_type.t] * Path.t[Module_ref.t] | Module_type of string * Module_type.t | Functor of {`body : list[t]; `name : string; `params : list[string * Module_type.t]; `result : option[Module_type.t]} | Module_apply of {`args : list[Module_arg.t]; `functor_ : Path.t[Module_ref.t]; `mty : option[Module_type.t]; `name : string} | Implicit_module of {`implicit_params : list[string * Module_type.t]; `mty : option[Module_type.t]; `name : string; `rhs : Implicit_module_rhs.t; `type_params : list[Type_decl.Param.t]} | Module_splice of string * Expr.t | Include of Expr.t | Expect_test of {`body : Expr.t; `name : string} | Bench of {`body : Expr.t; `name : string; `param : option[string * list[Expr.t]]} | Attributed of ptr[t * Attribute.t] | Attribute of {`name : string; `payload : option[string]} | Apply of ptr[Macro.t * t] | Include_apply of Macro.t * list[t] | Default_apply of Macro.t | Apply_rest of Macro.t
        val let_ : string -> list[string] -> Expr.t -> t
      end
      module Program : sig
        type t = list[Toplevel.t]
      end
      module Code : sig
        val erase : <'a>{..'b} -> Expr.t
        val run : <'a>{} -> 'a
      end
      module Type : sig
        type t['a]
        module Kind : sig
          type t = Variant of list[Constructor_ref.t * list[Type_expr.t]] | Record of list[Field_ref.t * Type_expr.t] | Alias of Type_expr.t
        end
        module Decl : sig
          type t = { params : list[Type_decl.Param.t]; kind : Kind.t }
        end
        val expr : t['a] -> Type_expr.t with 'a : unsized
        val decl : Type_ref.t -> option[Decl.t]
      end
      module Layout : sig
        val size_of : Type.t['a] -> int
      end
    end
    module Core : sig
      module Bitset : sig
        type t
        val create : int -> t
        val length : t -> int
        val copy : t -> t
        val mem : t -> int -> bool
        val add : t -> int -> unit
        val remove : t -> int -> unit
        val union : t -> t -> t
        val inter : t -> t -> t
        val diff : t -> t -> t
        val cardinal : t -> int
        val to_list : t -> list[int]
        implicit module Free : Free with type t = t
        implicit module Copy : Copy with type t = t
      end
      module Bool : sig
        val not : bool -> bool
        val equal : bool -> bool -> bool
        val compare : bool -> bool -> int
        val to_string : bool -> string
        val of_string : string -> option[bool]
        val of_string_exn : string -> bool
      end
      module Bytes : sig
        type t
        val length : t -> int
        val get : t -> int -> char
        val set : t -> int -> char -> unit
        val make : int -> char -> t
        val create : int -> t
        val init : int -> (int -> char) -> t
        val of_string : string -> t
        val to_string : t -> string
        val copy : t -> t
        val sub : t -> int -> int -> t
        val fill : t -> int -> int -> char -> unit
        val blit : t -> int -> t -> int -> int -> unit
        implicit module Free : Free with type t = t
        implicit module Copy : Copy with type t = t
      end
      module Buffer : sig
        type t
        val create : unit -> t
        val length : t -> int
        val contents : t -> string
        val clear : t -> unit
        val add_string : t -> string -> unit
        val add_char : t -> char -> unit
        val add_substring : t -> string -> int -> int -> unit
        val add_bytes : t -> Bytes.t -> unit
        val add_buffer : t -> t -> unit
        implicit module Free : Free with type t = t
        implicit module Copy : Copy with type t = t
      end
      module Char : sig
        val equal : char -> char -> bool
        val code : char -> int
        val compare : char -> char -> int
        val of_code : int -> option[char]
        val of_code_exn : int -> char
        val to_string : char -> string
        val is_digit : char -> bool
        val is_lowercase : char -> bool
        val is_uppercase : char -> bool
        val is_alpha : char -> bool
        val is_alphanum : char -> bool
        val is_whitespace : char -> bool
        val is_print : char -> bool
        val lowercase : char -> char
        val uppercase : char -> char
      end
      module Copy : sig
        val derive : Stag.Type.t['a] -> list[Stag.Toplevel.t]
      end
      module Copy_free_derive : sig
        module Instance : sig
          type t = Free | Copy
        end
        val derive : Instance.t -> Stag.Type.t['a] -> list[Stag.Toplevel.t] with 'a : unsized
      end
      module Deque : sig
        type t['a]
        val create : unit -> t['a]
        val length : t['a] -> int with 'a : unsized
        val is_empty : t['a] -> bool with 'a : unsized
        val push_back : t['a] -> 'a -> unit
        val push_front : t['a] -> 'a -> unit
        val peek_front : t['a] -> option['a]
        val peek_back : t['a] -> option['a]
        val pop_front : t['a] -> option['a]
        val pop_back : t['a] -> option['a]
        val clear : t['a] -> unit
        val get : t['a] -> int -> 'a
        val iter : ('a -> 'b) -> t['a] -> unit
        val to_list : t['a] -> list['a]
        val of_list : list['a] -> t['a]
        implicit module Free {E : Free} : Free with type t = t[E.t]
        implicit module Copy {E : Copy} : Copy with type t = t[E.t]
      end
      module Doubly_linked : sig
        type t['a]
        type handle['a]
        val create : unit -> t['a] with 'a : unsized
        val length : t['a] -> int with 'a : unsized
        val is_empty : t['a] -> bool with 'a : unsized
        val first : t['a] -> option[handle['a]] with 'a : unsized
        val last : t['a] -> option[handle['a]] with 'a : unsized
        val is_linked : handle['a] -> bool
        val value : handle['a] -> 'a
        val prev : handle['a] -> option[handle['a]]
        val next : handle['a] -> option[handle['a]]
        val push_front : t['a] -> 'a -> handle['a]
        val push_back : t['a] -> 'a -> handle['a]
        val insert_before : handle['a] -> 'a -> handle['a]
        val insert_after : handle['a] -> 'a -> handle['a]
        val remove : handle['a] -> option['a]
        val pop_front : t['a] -> option['a]
        val pop_back : t['a] -> option['a]
        val clear : t['a] -> unit
        val to_list : t['a] -> list['a]
        val iter : ('a -> 'b) -> t['a] -> unit
        implicit module Free {E : Free} : Free with type t = t[E.t]
        implicit module Copy {E : Copy} : Copy with type t = t[E.t]
      end
      module Free : sig
        val derive : Stag.Type.t['a] -> list[Stag.Toplevel.t]
      end
      module Graph : sig
        type t['a]
        val create : {H : Hash} -> unit -> t[H.t]
        val length : t['a] -> int
        val mem : t['a] -> 'a -> bool
        val vertices : t['a] -> list['a]
        val add_vertex : t['a] -> 'a -> unit
        val add_edge : t['a] -> 'a -> 'a -> unit
        val successors : t['a] -> 'a -> list['a]
        val dfs : t['a] -> 'a -> list['a]
        val bfs : t['a] -> 'a -> list['a]
        val topological_sort : t['a] -> option[list['a]]
        val strongly_connected_components : t['a] -> list[list['a]]
      end
      module Hashtbl : sig
        type t['a, 'b]
        val create : {H : Hash} -> int -> t[H.t, 'a] with 'a : unsized
        val length : t['a, 'b] -> int with 'b : unsized
        val is_empty : t['a, 'b] -> bool with 'b : unsized
        val find : t['a, 'b] -> 'a -> option['b]
        val find_exn : t['a, 'b] -> 'a -> 'b
        val mem : t['a, 'b] -> 'a -> bool
        val set : t['a, 'b] -> 'a -> 'b -> unit
        val add : t['a, 'b] -> 'a -> 'b -> bool
        val remove : t['a, 'b] -> 'a -> unit
        val clear : t['a, 'b] -> unit with 'b : unsized
        val find_or_add : t['a, 'b] -> 'a -> (unit -> 'b) -> 'b
        val change : t['a, 'b] -> 'a -> (option['b] -> option['b]) -> unit
        val update : t['a, 'b] -> 'a -> (option['b] -> 'b) -> unit
        val iter : ('a -> 'b -> 'c) -> t['a, 'b] -> unit
        val fold : ('a -> 'b -> 'c -> 'c) -> t['a, 'b] -> 'c -> 'c
        val to_list : t['a, 'b] -> list['a * 'b]
        val keys : t['a, 'b] -> list['a]
        val values : t['a, 'b] -> list['b]
        val of_list : {H : Hash} -> list[H.t * 'a] -> t[H.t, 'a]
        implicit module Free {K : Free} {V : Free} : Free with type t = t[K.t, V.t]
        implicit module Copy {K : Copy} {V : Copy} : Copy with type t = t[K.t, V.t]
      end
      module Hash_set : sig
        type t['a] = Hashtbl.t['a, unit]
        val create : {H : Hash} -> int -> t[H.t]
        val length : t['a] -> int
        val is_empty : t['a] -> bool
        val mem : t['a] -> 'a -> bool
        val add : t['a] -> 'a -> bool
        val remove : t['a] -> 'a -> unit
        val clear : t['a] -> unit
        val iter : ('a -> 'b) -> t['a] -> unit
        val fold : ('a -> 'b -> 'b) -> t['a] -> 'b -> 'b
        val to_list : t['a] -> list['a]
        val of_list : {H : Hash} -> list[H.t] -> t[H.t]
      end
      module Heap : sig
        type t['a]
        val create_with : ('a @ local -> ('a @ local -> int) @ local external) -> t['a]
        val create : {E : Ord} -> unit -> t[E.t]
        val length : t['a] -> int
        val is_empty : t['a] -> bool
        val clear : t['a] -> unit
        val peek : t['a] -> option['a]
        val push : t['a] -> 'a -> unit
        val pop : t['a] -> option['a]
        val of_list_with : ('a @ local -> ('a @ local -> int) @ local external) -> list['a] -> t['a]
        val of_list : {E : Ord} -> list[E.t] -> t[E.t]
        implicit module Free {E : Free} : Free with type t = t[E.t]
        implicit module Copy {E : Copy} : Copy with type t = t[E.t]
      end
      module Int : sig
        val add : int -> int -> int
        val sub : int -> int -> int
        val mul : int -> int -> int
        val div : int -> int -> int
        val rem : int -> int -> int
        val neg : int -> int
        val equal : int -> int -> bool
        val compare : int -> int -> int
        val lt : int -> int -> bool
        val le : int -> int -> bool
        val gt : int -> int -> bool
        val ge : int -> int -> bool
        val band : int -> int -> int
        val bor : int -> int -> int
        val bxor : int -> int -> int
        val bnot : int -> int
        val ult : int -> int -> bool
        val ule : int -> int -> bool
        val ugt : int -> int -> bool
        val uge : int -> int -> bool
        val succ : int -> int
        val pred : int -> int
        val max_value : int
        val min_value : int
        val abs : int -> int
        val min : int -> int -> int
        val max : int -> int -> int
        val to_string : int -> string
        val of_string : string -> option[int]
        val of_string_exn : string -> int
      end
      module Intern : sig
        type t['a]
        val create : {H : Hash} -> unit -> t[H.t]
        val length : t['a] -> int
        val find : t['a] -> 'a -> option[int]
        val get : t['a] -> int -> 'a
        val intern : t['a] -> 'a -> int
        val canonicalise : t['a] -> 'a -> 'a
      end
      module List : sig
        val is_empty : list['a] -> bool
        val singleton : 'a -> list['a]
        val length : list['a] -> int
        val hd : list['a] -> option['a]
        val hd_exn : list['a] -> 'a
        val tl : list['a] -> option[list['a]]
        val tl_exn : list['a] -> list['a]
        val last : list['a] -> option['a]
        val last_exn : list['a] -> 'a
        val nth : list['a] -> int -> option['a]
        val nth_exn : list['a] -> int -> 'a
        val rev_append : list['a] -> list['a] -> list['a]
        val rev : list['a] -> list['a]
        val init : int -> (int -> 'a) -> list['a]
        val append : list['a] -> list['a] -> list['a]
        val fold_left : ('a -> 'b -> 'a) -> 'a -> list['b] -> 'a
        val fold_right : ('a -> 'b -> 'b) -> list['a] -> 'b -> 'b
        val rev_map : ('a -> 'b) -> list['a] -> list['b]
        val map : ('a -> 'b) -> list['a] -> list['b]
        val mapi : (int -> 'a -> 'b) -> list['a] -> list['b]
        val iter : ('a -> unit) -> list['a] -> unit
        val iteri : (int -> 'a -> unit) -> list['a] -> unit
        val filter_map : ('a -> option['b]) -> list['a] -> list['b]
        val filter : ('a -> bool) -> list['a] -> list['a]
        val partition : ('a -> bool) -> list['a] -> list['a] * list['a]
        val concat : list[list['a]] -> list['a]
        val concat_map : ('a -> list['b]) -> list['a] -> list['b]
        val count : ('a -> bool) -> list['a] -> int
        val find : ('a -> bool) -> list['a] -> option['a]
        val find_exn : ('a -> bool) -> list['a] -> 'a
        val find_map : ('a -> option['b]) -> list['a] -> option['b]
        val exists : ('a -> bool) -> list['a] -> bool
        val for_all : ('a -> bool) -> list['a] -> bool
        val mem : ('a -> 'b -> bool) -> 'a -> list['b] -> bool
        val equal : ('a -> 'b -> bool) -> list['a] -> list['b] -> bool
        val compare : ('a -> 'b -> int) -> list['a] -> list['b] -> int
        val take : int -> list['a] -> list['a]
        val drop : int -> list['a] -> list['a]
        val zip : list['a] -> list['b] -> option[list['a * 'b]]
        val zip_exn : list['a] -> list['b] -> list['a * 'b]
        val unzip : list['a * 'b] -> list['a] * list['b]
        val map2 : ('a -> 'b -> 'c) -> list['a] -> list['b] -> option[list['c]]
        val map2_exn : ('a -> 'b -> 'c) -> list['a] -> list['b] -> list['c]
        val iter2 : ('a -> 'b -> unit) -> list['a] -> list['b] -> option[unit]
        val fold_left2 : ('a -> 'b -> 'c -> 'a) -> 'a -> list['b] -> list['c] -> option['a]
        val max_elt : ('a -> 'a -> int) -> list['a] -> option['a]
        val min_elt : ('a -> 'a -> int) -> list['a] -> option['a]
        val assoc : ('a -> 'b -> bool) -> 'a -> list['b * 'c] -> option['c]
        val assoc_exn : ('a -> 'b -> bool) -> 'a -> list['b * 'c] -> 'c
        val sort : ('a -> 'a -> int) -> list['a] -> list['a]
        val dedup : ('a -> 'a -> int) -> list['a] -> list['a]
      end
      module Lru : sig
        type t['a, 'b, 'm0 : mode]
        val create : int -> ('a @ local -> ('a @ local -> int) @ local external) -> t['a, 'b, 'm0] with 'b : unsized
        val length : t['a, 'b, 'm0] -> int with 'b : unsized
        val find : t['a, 'b, 'm0] -> 'a -> option['b]
        val add : t['a, 'b, 'm0] -> 'a -> 'b -> unit
        val mem : t['a, 'b, 'm0] -> 'a -> bool with 'b : unsized
        val remove : t['a, 'b, 'm0] -> 'a -> unit
        val clear : t['a, 'b, 'm0] -> unit with 'b : unsized
        val to_list : t['a, 'b, 'm0] -> list['a * 'b]
        implicit module Free {K : Free} {V : Free} : Free with type t = t[K.t, V.t, gc]
        implicit module Copy {K : Copy} {V : Copy} : Copy with type t = t[K.t, V.t, gc]
      end
      module Map : sig
        type t['a, 'b, 'm0 : mode] = Empty | Node of box[node['a, 'b, 'm0]]
        type node['a, 'b, 'm0 : mode] = { left : t['a, 'b, 'm0]; key : 'a @@ 'm0; value : 'b @@ 'm0; right : t['a, 'b, 'm0]; height : int }
        val empty : t['a, 'b, 'm0] with 'a : unsized and 'b : unsized
        val is_empty : t['a, 'b, 'm0] -> bool with 'a : unsized and 'b : unsized
        val height : t['a, 'b, 'm0] -> int
        val min_binding : t['a, 'b, 'm0] -> option['a * 'b]
        val max_binding : t['a, 'b, 'm0] -> option['a * 'b]
        val singleton : 'a -> 'b -> t['a, 'b, 'm0]
        val add : ('a -> 'a -> int) -> t['a, 'b, 'm0] -> 'a -> 'b -> t['a, 'b, 'm1]
        val find : ('a -> 'b -> int) -> t['b, 'c, 'm0] -> 'a -> option['c]
        val mem : ('a -> 'b -> int) -> t['b, 'c, 'm0] -> 'a -> bool
        val remove : ('a -> 'b -> int) -> t['b, 'c, 'm0] -> 'a -> t['b, 'c, 'm1]
        val update : ('a -> 'a -> int) -> t['a, 'b, 'm0] -> 'a -> (option['b] -> option['b]) -> t['a, 'b, 'm1]
        val fold : ('a -> 'b -> 'c -> 'c) -> t['a, 'b, 'm0] -> 'c -> 'c
        val iter : ('a -> 'b -> 'c) -> t['a, 'b, 'm0] -> unit
        val map : ('a -> 'b -> 'c) -> t['a, 'b, 'm0] -> t['a, 'c, 'm1]
        val filter : ('a -> 'b -> bool) -> t['a, 'b, 'm0] -> t['a, 'b, 'm1]
        val cardinal : t['a, 'b, 'm0] -> int
        val to_list : t['a, 'b, 'm0] -> list['a * 'b]
        val of_list : ('a -> 'a -> int) -> list['a * 'b] -> t['a, 'b, 'm0]
        implicit module Free {K : Free} {V : Free} : Free with type t = t[K.t, V.t, gc]
        implicit module Copy {K : Copy} {V : Copy} : Copy with type t = t[K.t, V.t, gc]
      end
      module Memo : sig
        val create : {H : Hash} -> (H.t -> 'a) -> H.t -> 'a
        val recursive : {H : Hash} -> ((H.t -> 'a) -> H.t -> 'a) -> H.t -> 'a
      end
      module Nonempty_list : sig
        type t['a]
        val create : 'a -> list['a] -> t['a]
        val singleton : 'a -> t['a]
        val head : t['a] -> 'a
        val tail : t['a] -> list['a]
        val to_list : t['a] -> list['a]
        val cons : 'a -> t['a] -> t['a]
        val of_list : list['a] -> option[t['a]]
        val length : t['a] -> int
        val map : ('a -> 'b) -> t['a] -> t['b]
        val iter : ('a -> unit) -> t['a] -> unit
        val fold_left : ('a -> 'b -> 'a) -> 'a -> t['b] -> 'a
        val reduce : ('a -> 'a -> 'a) -> t['a] -> 'a
        val last : t['a] -> 'a
        val append : t['a] -> t['a] -> t['a]
      end
      module Option : sig
        val some : 'a -> option['a]
        val is_some : option['a] -> bool
        val is_none : option['a] -> bool
        val value : option['a] -> 'a -> 'a
        val value_exn : option['a] -> 'a
        val value_map : ('a -> 'b) -> 'b -> option['a] -> 'b
        val map : ('a -> 'b) -> option['a] -> option['b]
        val bind : option['a] -> ('a -> option['b]) -> option['b]
        val join : option[option['a]] -> option['a]
        val iter : ('a -> unit) -> option['a] -> unit
        val fold : ('a -> 'b -> 'a) -> 'a -> option['b] -> 'a
        val exists : ('a -> bool) -> option['a] -> bool
        val for_all : ('a -> bool) -> option['a] -> bool
        val filter : ('a -> bool) -> option['a] -> option['a]
        val first_some : option['a] -> option['a] -> option['a]
        val both : option['a] -> option['b] -> option['a * 'b]
        val to_list : option['a] -> list['a]
        val equal : ('a -> 'b -> bool) -> option['a] -> option['b] -> bool
      end
      module Ordered_map : sig
        type t['a, 'b]
        val empty_with : ('a @ local -> ('a @ local -> int) @ local external) -> t['a, 'b] with 'b : unsized
        val empty : {K : Ord} -> unit -> t[K.t, 'a] with 'a : unsized
        val empty_like : t['a, 'b] -> t['a, 'b]
        val is_empty : t['a, 'b] -> bool with 'b : unsized
        val cardinal : t['a, 'b] -> int
        val min_binding : t['a, 'b] -> option['a * 'b]
        val max_binding : t['a, 'b] -> option['a * 'b]
        val mem : t['a, 'b] -> 'a -> bool
        val find : t['a, 'b] -> 'a -> option['b]
        val add : t['a, 'b] -> 'a -> 'b -> t['a, 'b]
        val remove : t['a, 'b] -> 'a -> t['a, 'b]
        val update : t['a, 'b] -> 'a -> (option['b] -> option['b]) -> t['a, 'b]
        val iter : ('a -> 'b -> 'c) -> t['a, 'b] -> unit
        val fold : ('a -> 'b -> 'c -> 'c) -> t['a, 'b] -> 'c -> 'c
        val to_list : t['a, 'b] -> list['a * 'b]
        val map : ('a -> 'b -> 'c) -> t['a, 'b] -> t['a, 'c]
        val filter : ('a -> 'b -> bool) -> t['a, 'b] -> t['a, 'b]
        val of_list : {K : Ord} -> list[K.t * 'a] -> t[K.t, 'a]
        val union : ('a -> 'b -> 'b -> option['b]) -> t['a, 'b] -> t['a, 'b] -> t['a, 'b]
        implicit module Free {K : Free} {V : Free} : Free with type t = t[K.t, V.t]
        implicit module Copy {K : Copy} {V : Copy} : Copy with type t = t[K.t, V.t]
      end
      module Multimap : sig
        type t['a, 'b]
        val empty : {K : Ord} -> unit -> t[K.t, 'a]
        val is_empty : t['a, 'b] -> bool with 'b : unsized
        val mem : t['a, 'b] -> 'a -> bool
        val remove : t['a, 'b] -> 'a -> t['a, 'b]
        val find : t['a, 'b] -> 'a -> list['b] with 'b : unsized
        val add : t['a, 'b] -> 'a -> 'b -> t['a, 'b]
        val iter : ('a -> 'b -> unit) -> t['a, 'b] -> unit
        val to_list : t['a, 'b] -> list['a * list['b]]
        implicit module Free {K : Free} {V : Free} : Free with type t = t[K.t, V.t]
        implicit module Copy {K : Copy} {V : Copy} : Copy with type t = t[K.t, V.t]
      end
      module Queue : sig
        type t['a] = Deque.t['a]
        val create : unit -> Deque.t['a]
        val of_list : list['a] -> Deque.t['a]
        val to_list : Deque.t['a] -> list['a]
        val length : Deque.t['a] -> int with 'a : unsized
        val is_empty : Deque.t['a] -> bool with 'a : unsized
        val clear : Deque.t['a] -> unit
        val enqueue : Deque.t['a] -> 'a -> unit
        val dequeue : Deque.t['a] -> option['a]
        val peek : Deque.t['a] -> option['a]
        val iter : ('a -> 'b) -> Deque.t['a] -> unit
      end
      module Result : sig
        val is_ok : result['a, 'b] -> bool
        val is_error : result['a, 'b] -> bool
        val map : ('a -> 'b) -> result['a, 'c] -> result['b, 'c]
        val map_error : ('a -> 'b) -> result['c, 'a] -> result['c, 'b]
        val bind : result['a, 'b] -> ('a -> result['c, 'b]) -> result['c, 'b]
        val join : result[result['a, 'b], 'b] -> result['a, 'b]
        val iter : ('a -> unit) -> result['a, 'b] -> unit
        val ok : result['a, 'b] -> option['a]
        val error : result['a, 'b] -> option['b]
        val ok_exn : result['a, 'b] -> 'a
        val of_option : option['a] -> 'b -> result['a, 'b]
        val all : list[result['a, 'b]] -> result[list['a], 'b]
        val combine : ('a -> 'b -> 'c) -> ('d -> 'd -> 'd) -> result['a, 'd] -> result['b, 'd] -> result['c, 'd]
        val equal : ('a -> 'b -> bool) -> ('c -> 'd -> bool) -> result['a, 'c] -> result['b, 'd] -> bool
      end
      module Seq : sig
        type t['a]
        type node['a] = Done | Next of box['a * t['a]]
        val force : t['a] -> node['a] with 'a : unsized
        val empty : t['a] with 'a : unsized
        val cons : 'a -> t['a] -> t['a]
        val singleton : 'a -> t['a]
        val unfold : ('a -> option['b * 'a]) -> 'a -> t['b]
        val of_list : list['a] -> t['a]
        val map : ('a -> 'b) -> t['a] -> t['b]
        val filter : ('a -> bool) -> t['a] -> t['a]
        val take : int -> t['a] -> t['a]
        val fold_left : ('a -> 'b -> 'a) -> 'a -> t['b] -> 'a
        val iter : ('a -> unit) -> t['a] -> unit
        val to_list : t['a] -> list['a]
      end
      module Set : sig
        type t['a] = Ordered_map.t['a, unit]
        val empty : {K : Ord} -> unit -> t[K.t]
        val empty_with : ('a @ local -> ('a @ local -> int) @ local external) -> t['a]
        val is_empty : t['a] -> bool
        val cardinal : t['a] -> int
        val add : t['a] -> 'a -> Ordered_map.t['a, unit]
        val remove : t['a] -> 'a -> Ordered_map.t['a, unit]
        val mem : t['a] -> 'a -> bool
        val singleton : {K : Ord} -> K.t -> t[K.t]
        val fold : ('a -> 'b -> 'b) -> t['a] -> 'b -> 'b
        val iter : ('a -> 'b) -> t['a] -> unit
        val filter : ('a -> bool) -> t['a] -> Ordered_map.t['a, unit]
        val to_list : t['a] -> list['a]
        val of_list : {K : Ord} -> list[K.t] -> t[K.t]
        val min_elt : t['a] -> option['a]
        val max_elt : t['a] -> option['a]
        val union : t['a] -> Ordered_map.t['a, unit] -> Ordered_map.t['a, unit]
        val inter : t['a] -> Ordered_map.t['a, unit] -> Ordered_map.t['a, unit]
        val diff : t['a] -> Ordered_map.t['a, unit] -> Ordered_map.t['a, unit]
        val subset : t['a] -> Ordered_map.t['a, unit] -> bool
      end
      module Sexp : sig
        type t = Atom of string | List of list[t]
        val equal : t -> t -> bool
        val to_string : t -> string
        val to_string_hum : t -> string
        module Of_sexp_error : sig
          type t = { message : string; sexp : Sexp.t }
          val create : string -> Sexp.t -> t
          val to_string : t -> string
          val sexp_of_t : t -> Sexp.t
          val t_of_sexp_exn : Sexp.t -> t
          val t_of_sexp : Sexp.t -> result[t, t]
        end
        exception Of_sexp_error of Of_sexp_error.t
        module Parse_error : sig
          type t = { message : string; offset : int; line : int; col : int }
          val create : string -> int -> string -> t
          val to_string : t -> string
          val sexp_of_t : t -> Sexp.t
          val t_of_sexp_exn : Sexp.t -> t
          val t_of_sexp : Sexp.t -> result[t, Of_sexp_error.t]
        end
        val of_string : string -> result[t, Parse_error.t]
        val of_string_many : string -> result[list[t], Parse_error.t]
        exception Parse_error of Parse_error.t
        val of_string_exn : string -> t
        val of_string_many_exn : string -> list[t]
        val of_sexp_exn : ('a -> result['b, Of_sexp_error.t]) -> 'a -> 'b
        val sexp_of_unit : unit -> t
        val unit_of_sexp : t -> result[unit, Of_sexp_error.t]
        val sexp_of_bool : bool -> t
        val bool_of_sexp : t -> result[bool, Of_sexp_error.t]
        val sexp_of_int : int -> t
        val int_of_sexp : t -> result[int, Of_sexp_error.t]
        val sexp_of_char : char -> t
        val char_of_sexp : t -> result[char, Of_sexp_error.t]
        val sexp_of_string : string -> t
        val string_of_sexp : t -> result[string, Of_sexp_error.t]
        val sexp_of_list : ('a -> t) -> list['a] -> t
        val sexp_of_ptr : ('a -> 'b) -> ptr['a] -> 'b
        val sexp_of_box : ('a -> 'b) -> box['a] -> 'b
        val list_of_sexp : (t -> result['a, Of_sexp_error.t]) -> t -> result[list['a], Of_sexp_error.t]
        val sexp_of_option : ('a -> t) -> option['a] -> t
        val option_of_sexp : (t -> result['a, Of_sexp_error.t]) -> t -> result[option['a], Of_sexp_error.t]
        val sexp_of_pair : ('a -> t) -> ('b -> t) -> 'a * 'b -> t
        val pair_of_sexp : (t -> result['a, Of_sexp_error.t]) -> (t -> result['b, Of_sexp_error.t]) -> t -> result['a * 'b, Of_sexp_error.t]
        val sexp_of_triple : ('a -> t) -> ('b -> t) -> ('c -> t) -> 'a * 'b * 'c -> t
        val triple_of_sexp : (t -> result['a, Of_sexp_error.t]) -> (t -> result['b, Of_sexp_error.t]) -> (t -> result['c, Of_sexp_error.t]) -> t -> result['a * 'b * 'c, Of_sexp_error.t]
        val sexp_of_result : ('a -> t) -> ('b -> t) -> result['a, 'b] -> t
        val result_of_sexp : (t -> result['a, Of_sexp_error.t]) -> (t -> result['b, Of_sexp_error.t]) -> t -> result[result['a, 'b], Of_sexp_error.t]
        val sexp_of_t : t -> t
        val t_of_sexp : t -> result[t, Of_sexp_error.t]
        val unit_of_sexp_exn : t -> unit
        val bool_of_sexp_exn : t -> bool
        val int_of_sexp_exn : t -> int
        val char_of_sexp_exn : t -> char
        val string_of_sexp_exn : t -> string
        val list_of_sexp_exn : (t -> result['a, Of_sexp_error.t]) -> t -> list['a]
        val ptr_of_sexp : ('a -> result['b, 'c]) -> 'a -> result[ptr['b], 'c]
        val ptr_of_sexp_exn : ('a -> result['b, Of_sexp_error.t]) -> 'a -> ptr['b]
        val box_of_sexp : ('a -> result['b, 'c]) -> 'a -> result[box['b], 'c]
        val box_of_sexp_exn : ('a -> result['b, Of_sexp_error.t]) -> 'a -> box['b]
        val option_of_sexp_exn : (t -> result['a, Of_sexp_error.t]) -> t -> option['a]
        val result_of_sexp_exn : (t -> result['a, Of_sexp_error.t]) -> (t -> result['b, Of_sexp_error.t]) -> t -> result['a, 'b]
        val t_of_sexp_exn : t -> t
        val sexp_of_array : ('a -> t) -> array['a] -> t
        val array_of_sexp : (t -> result['a, Of_sexp_error.t]) -> t -> result[array['a], Of_sexp_error.t]
        val array_of_sexp_exn : (t -> result['a, Of_sexp_error.t]) -> t -> array['a]
        type sexp = t
        module type Sexp = sig
          type t
          val to_sexp : t -> sexp
          val of_sexp_exn : sexp -> t
          val of_sexp : sexp -> result[t, Of_sexp_error.t]
        end
        val encode : {S : Sexp} -> S.t -> sexp
        val decode_exn : {S : Sexp} -> sexp -> S.t
        val decode : {S : Sexp} -> sexp -> result[S.t, Of_sexp_error.t]
        implicit module Unit_sexp : Sexp with type t = unit
        implicit module Bool_sexp : Sexp with type t = bool
        implicit module Char_sexp : Sexp with type t = char
        implicit module Int_sexp : Sexp with type t = int
        implicit module String_sexp : Sexp with type t = string
        implicit module T_sexp : Sexp with type t = sexp
        implicit module Of_sexp_error_sexp : Sexp with type t = Of_sexp_error.t
        implicit module Parse_error_sexp : Sexp with type t = Parse_error.t
        implicit module Option_sexp {E : Sexp} : Sexp with type t = option[E.t]
        implicit module List_sexp {E : Sexp} : Sexp with type t = list[E.t]
        implicit module Result_sexp {A : Sexp} {E : Sexp} : Sexp with type t = result[A.t, E.t]
        implicit module Array_sexp {E : Sexp} : Sexp with type t = array[E.t]
        implicit module Box_sexp {E : Sexp} : Sexp with type t = box[E.t]
        implicit module Ptr_sexp {E : Sexp} : Sexp with type t = ptr[E.t]
        implicit module Pair_sexp {A : Sexp} {B : Sexp} : Sexp with type t = A.t * B.t
        implicit module Triple_sexp {A : Sexp} {B : Sexp} {C : Sexp} : Sexp with type t = A.t * B.t * C.t
        val derive : Stag.Type.t['a] -> list[Stag.Toplevel.t]
        val derive_decl : Stag.Toplevel.t -> list[Stag.Toplevel.t]
        val sexp_of : Stag.Type.t['a] -> Stag.Expr.t
        val of_sexp : Stag.Type.t['a] -> Stag.Expr.t
        val of_sexp_raising : Stag.Type.t['a] -> Stag.Expr.t
        module Deriving : sig
          val field : string -> t -> t
          val catch : ('a -> 'b) -> 'a -> result['b, Of_sexp_error.t]
          val capitalize : t -> t
          val variant_error : string -> list[string] -> list[string] -> t -> 'a
          val poly_variant_error : string -> list[string] -> list[string] -> t -> 'a
          val tuple_error : string -> int -> t -> 'a
          val record_fields : string -> list[string] -> t -> list[t]
        end
      end
      module Sexp_derive : sig
        module Dir : sig
          type t = To_sexp | Of_sexp | Of_sexp_exn
        end
        val derive : Stag.Type.t['a] -> list[Stag.Toplevel.t] with 'a : unsized
        val expr : string -> Dir.t -> Stag.Type.t['a] -> Stag.Expr.t with 'a : unsized
      end
      module Sexp_parser : sig
        val one : string -> result[Sexp.t, Sexp.Parse_error.t]
        val many : string -> result[list[Sexp.t], Sexp.Parse_error.t]
      end
      module Sexp_printer : sig
        val to_string : Sexp.t -> string
        val to_string_hum : Sexp.t -> string
      end
      module Stack : sig
        type t['a]
        val create : unit -> t['a]
        val length : t['a] @ local external read_only -> int
        val is_empty : t['a] -> bool
        val clear : t['a] @ local external -> unit
        val push : t['a] -> 'a -> unit
        val pop : t['a] @ local external -> option['a]
        val peek : t['a] -> option['a]
        val to_list : t['a] -> list['a]
        val of_list : list['a] -> t['a]
        implicit module Free {E : Free} : Free with type t = t[E.t]
        implicit module Copy {E : Copy} : Copy with type t = t[E.t]
      end
      module String : sig
        val length : string -> int
        val get : string -> int -> char
        val sub : string -> int -> int -> string
        val append : string -> string -> string
        val equal : string -> string -> bool
        val compare : string -> string -> int
        val is_empty : string -> bool
        val of_char : char -> string
        val concat : string -> list[string] -> string
        val init : int -> (int -> char) -> string
        val make : int -> char -> string
        val to_list : string -> list[char]
        val of_list : list[char] -> string
        val fold_left : ('a -> char -> 'a) -> 'a -> string -> 'a
        val iter : (char -> unit) -> string -> unit
        val map : (char -> char) -> string -> string
        val lowercase : string -> string
        val uppercase : string -> string
        val capitalize : string -> string
        val for_all : (char -> bool) -> string -> bool
        val exists : (char -> bool) -> string -> bool
        val index : string -> char -> option[int]
        val rindex : string -> char -> option[int]
        val index_exn : string -> char -> int
        val rindex_exn : string -> char -> int
        val contains : string -> char -> bool
        val prefix : string -> int -> string
        val suffix : string -> int -> string
        val drop_prefix : string -> int -> string
        val drop_suffix : string -> int -> string
        val starts_with : string -> string -> bool
        val ends_with : string -> string -> bool
        val drop_while : (char -> bool) -> string -> string
        val strip : string -> string
        val split_on_char : char -> string -> list[string]
        val split_on_string : string -> string -> list[string]
        val escaped : string -> string
      end
      module Trie : sig
        type t['a]
        val empty : t['a]
        val is_empty : t['a] -> bool
        val subtrie : t['a] -> string -> t['a]
        val find : t['a] -> string -> option['a]
        val mem : t['a] -> string -> bool
        val update : t['a] -> string -> (option['a] -> option['a]) -> t['a]
        val add : t['a] -> string -> 'a -> t['a]
        val remove : t['a] -> string -> t['a]
        val longest_prefix : t['a] -> string -> option[int * 'a]
      end
      module Union_find : sig
        type t
        val create : int -> t
        val length : t -> int
        val add : t -> int
        val find : t -> int -> int
        val same : t -> int -> int -> bool
        val size : t -> int -> int
        val union : t -> int -> int -> bool
        val representatives : t -> array[int]
        implicit module Free : Free with type t = t
        implicit module Copy : Copy with type t = t
      end
      module Vec : sig
        type t['a] = array['a]
        val create : unit -> array['a]
        val init : int -> (int -> 'a) -> array['a]
        val of_list : list['a] -> array['a]
        val to_list : array['a] -> list['a]
        val length : array['a] @ local external read_only -> int
        val is_empty : array['a] -> bool
        val get : array['a] -> int @ local -> 'a
        val set : array['a] -> int @ local -> ('a -> unit) @ global
        val push : array['a] -> 'a -> unit
        val pop : array['a] @ local external -> option['a]
        val clear : array['a] @ local external -> unit
        val iter : ('a -> 'b) -> array['a] -> unit
        val map : ('a -> 'b) -> array['a] -> array['b]
        val fold_left : ('a -> 'b -> 'a) -> 'a -> array['b] -> 'a
        val last : array['a] -> option['a]
        val swap : array['a] -> int -> int -> unit
        val swap_remove : array['a] -> int -> option['a]
        val truncate : array['a] -> int -> unit
        val append : array['a] -> array['a] -> unit
      end
      module Worklist : sig
        type t['a]
        val create : {H : Hash} -> unit -> t[H.t]
        val length : t['a] -> int
        val is_empty : t['a] -> bool
        val mem : t['a] -> 'a -> bool
        val enqueue : t['a] -> 'a -> unit
        val dequeue : t['a] -> option['a]
        val clear : t['a] -> unit
        val drain : ('a -> 'b) -> t['a] -> unit
      end
    end
    |}]
;;

(* The refs of the constructors in [value], by name. *)
let rec constructors_of (value : Treewalk.Value.t) =
  let union values =
    List.map values ~f:constructors_of
    |> List.fold ~init:Canonical_name.Map.empty ~f:(fun acc refs ->
      Map.merge_skewed acc refs ~combine:(fun ~key:_ ref _ -> ref))
  in
  match value with
  | Construct (ref, args) -> Map.set (union args) ~key:ref.name ~data:ref
  | Tuple values -> union values
  | Poly_record fields -> union (Map.data fields)
  | Ptr { cell; path } ->
    constructors_of (Treewalk.Value.load ~cell ~path |> ok_exn)
  | Box value -> constructors_of value
  | _ -> Canonical_name.Map.empty
;;

let round_trip_sources =
  [ {|
type nat = Z | S of nat
type list['a] = Nil | Cons of box['a * list['a]]
type with_x[{..'r}] = {`x : int; ..'r}
type point = {x : int; y : M.t}
type void = |
type t
type f = int -> bool * string
type tags[{..'r}] = [`A of int | `B; ..'r]
type closed = [`A | `B of {}]
type code['a] = <'a>{x : int; y : bool; ..'r} -> <int>{}
type assigns = <unit>{x : mut int; y : mut (int -> int); z : immut int}
type args = with_x[{`y : int}] * list[{}] * list['a] * with_x[{..'r}]
|}
  ; {|
let f x (y : int) (_ : bool) : t = x
let lits = (1, true, false, 'c', "s\n", ())
let g = M.N.x
let h = (x : list['a])
let app = f x y
let fns = (fun x -> x, fun (x : int) _ -> fun y -> x)
let l = let z = 1 in let w (a : int) : int = a in z; w
let c = (C, C 1, C (1, 2), C ((1, 2)), M.C x)
let r = ({x = 1; M.y = 2}, r.x, r.M.x, {r with x = 1; M.y = 2})
let m = match e with | _ -> 1 | x -> 2 | 1 -> 3 | 'c' -> 4 | "s" -> 5 | true -> 6 | () -> 7
let p = match e with (a, b) -> a | C -> 1 | C p -> 2 | M.C (p, q) -> 3 | C ((p, q)) -> 3 | {x = p; M.y = q} -> 4
let q = match e with `A -> 1 | `A p -> 2 | {`x = p} -> 3 | {`x = p; ..} -> 4 | {`x = p; ..rest} -> 5
let poly = ({`x = 1; `y = true}, r.`x, {`x = v; `y = w | r}, r \ `x, {r with `x = v}, `A, `A e)
let staged = .< .~e >.
let splices = (.~(f x), .~e.{}, .~e.{x = e1; y})
let types = (type t, type M.t, type list['a], type (int * t), f (type t))
let exns = match f x with y -> y | exception E -> 1 | exception M.F (a, b) -> 2 | exception e -> raise e
let%bench "fib" = fib 20
let%bench "sort" n in [100; f 1000] = sort n
let mut counter = 0
let mut xs : list[int] = []
let mutation = let mut x = 1 in let mut y : int = 2 in x <- y; M.counter <- x
|}
  ; {stag|
module M = struct
  let x = 1
  module N = struct
    type t = A
  end
end
let%expect_test "power" =
  print_int (Int.add 3 2);
  [%expect {| 5 |}];
  [%expect]
module G = .~(gen 1)
include .~gen
exception E
exception F of int * list['a]
exception G of (int * string)
|stag}
  ; {|
type spliced = .~kind
let quoted = .< struct type t = .~kind let x : .~ty = .~e include .~items end >.
|}
  ; {|
type r = {x : int @@ global; y : (int @ local -> int @ 'm) @@ global; z : int}
type v = A of int @@ global * int | B of (int -> int) @@ global
let f (x @ local) (y : int @ 'm) : int @ global portable = exclave_ stack_ (x, y)
let g (h : int @ local -> int @ 'm -> (int -> int @ local) @ global) = h 1 [@nontail]
let annotated = ((f : (int -> int) @ local), (f @ local portable gc))
let annotated_exprs = ((f 1 : int @ local), (stack_ (Some 1) @ local), (((x : int)) : int))
let x @ const = stack_ (Some (f x [@nontail]), `A (g y [@nontail]))
let mut counter : int @ static = 0
let compose : ('b @ 'n -> 'c) -> ('a -> 'b @ 'm) -> 'a -> 'c with 'm <= 'n and portable <= 'm = compose
let h (x : int @ 'm with 'm <= portable) = (x : int with const <= 'm)
let offsets = ((.`y), (.x), (.x.`y))
|}
  ]
;;

(* By name, those [to_value] makes from [round_trip_sources]. *)
let round_trip_constructors =
  List.map round_trip_sources ~f:(fun source ->
    constructors_of (Syntax_value.Program.to_value (parse source)))
  |> List.reduce_exn ~f:(Map.merge_skewed ~combine:(fun ~key:_ ref _ -> ref))
;;

let%expect_test "round trips, modulo locations" =
  List.iter round_trip_sources ~f:(fun source ->
    let program = parse source in
    match
      Syntax_value.Program.of_value
        (Syntax_value.Program.to_value program)
        ~loc:Loc.none
    with
    | Error error -> print_error error
    | Ok program' ->
      print_s
        [%message "" ~equal:(Syntax.Program.equal program program' : bool)]);
  [%expect
    {|
    (equal true)
    (equal true)
    (equal true)
    (equal true)
    (equal true)
    |}]
;;

let%expect_test "constructors are made as the typechecker resolves them" =
  let signature =
    List.filter (Lazy.force prelude_signature) ~f:(function
      | Module { name = "Core"; _ } | Type { name = "result"; _ } -> false
      | _ -> true)
  in
  (* A function matching every constructor of each variant of the prelude that
     syntax values may use. *)
  let rec probes path (items : Signature.t) =
    List.concat_map items ~f:(function
      | Module { name; items } -> probes (path @ [ name ]) items
      | Type { kind = Variant constructors; _ } ->
        [ List.map constructors ~f:(fun { name; args } ->
            let args =
              match List.length args with
              | 0 -> ""
              | 1 -> " _"
              | n ->
                sprintf
                  " (%s)"
                  (String.concat ~sep:", " (List.init n ~f:(Fn.const "_")))
            in
            sprintf "%s%s -> 0" (String.concat ~sep:"." (path @ [ name ])) args)
          |> String.concat ~sep:" | "
        ]
      | Type _
      | Exception _
      | Value _
      | Module_alias _
      | Module_type _
      | Module_functor _
      | Functor _
      | Implicit_module _ -> [])
  in
  let source =
    List.mapi
      (probes [] signature)
      ~f:(sprintf "let probe%d x = match x with %s")
    |> String.concat ~sep:"\n"
  in
  let typechecker =
    match
      Driver.check_files
        ~interpreter:Treewalk.interpreter
        [ { path = "probe.stag"; contents = source } ]
    with
    | Error error -> raise_s [%sexp (error : Driver.Error.t list)]
    | Ok driver ->
      List.concat_map (Driver.checked driver).program.sccs ~f:(fun scc ->
        List.concat_map scc.members ~f:(fun (member : Typed.Toplevel.t) ->
          match member.body.desc with
          | Match { cases; _ }
            when match Typed.Toplevel_ident.name member.ident with
                 | { module_ = { root = Program; segments = Name "Probe" :: _ }
                   ; _
                   } -> true
                 | _ -> false ->
            List.map cases ~f:(fun ((pattern : Typed.Pattern.t), _) ->
              match pattern.desc with
              | Construct (ref, _) -> ref.name, ref
              | _ -> raise_s [%message "Not a constructor pattern"])
          | _ -> []))
      |> Canonical_name.Map.of_alist_exn
  in
  (* Those not made from source are made only by reflection. *)
  let sexp_of_ref = [%sexp_of: Typed.Constructor_ref.t] in
  let reflected =
    Map.keys typechecker
    |> List.filter ~f:(fun name -> not (Map.mem round_trip_constructors name))
  in
  print_s
    [%message
      ""
        ~constructors:(Map.length typechecker : int)
        (reflected : Canonical_name.t list)
        ~others_same_as_to_value:
          (Map.for_alli round_trip_constructors ~f:(fun ~key ~data ->
             Option.exists (Map.find typechecker key) ~f:(fun ref ->
               Sexp.equal (sexp_of_ref ref) (sexp_of_ref data)))
           : bool)];
  [%expect
    {|
    ((constructors 236)
     (reflected
      (prelude.Return prelude.Yield prelude.Stag.Expr.Addr
       prelude.Stag.Expr.Apply_macro prelude.Stag.Expr.Array
       prelude.Stag.Expr.At_offset prelude.Stag.Expr.Attributed
       prelude.Stag.Expr.Coroutine prelude.Stag.Expr.Deref
       prelude.Stag.Expr.Forget prelude.Stag.Expr.Implicit_app
       prelude.Stag.Expr.Index prelude.Stag.Expr.Index_set
       prelude.Stag.Expr.Let_module prelude.Stag.Expr.Let_nonrec
       prelude.Stag.Expr.Region prelude.Stag.Expr.Sealed prelude.Stag.Expr.Store
       prelude.Stag.Expr.Yield prelude.Stag.Expr.Yield_from
       prelude.Stag.Implicit_module_rhs.Implicit_alias
       prelude.Stag.Implicit_module_rhs.Implicit_apply
       prelude.Stag.Implicit_module_rhs.Implicit_struct prelude.Stag.Macro.Expr
       prelude.Stag.Macro.Path prelude.Stag.Mode_expr.Bounded
       prelude.Stag.Mode_expr.Exclave prelude.Stag.Mode_expr.Meet_vars
       prelude.Stag.Mode_expr.Var_at prelude.Stag.Mode_expr.Var_bounded
       prelude.Stag.Mode_expr.Atom.External
       prelude.Stag.Mode_expr.Atom.Nonportable
       prelude.Stag.Mode_expr.Atom.Read_only prelude.Stag.Mode_expr.Atom.Regional
       prelude.Stag.Mode_expr.Atom.Writable prelude.Stag.Mode_expr.Axis.Access
       prelude.Stag.Mode_expr.Axis.Locality
       prelude.Stag.Mode_expr.Axis.Provenance prelude.Stag.Mode_expr.Axis.Stage
       prelude.Stag.Mode_expr.Bound.At_least prelude.Stag.Mode_expr.Bound.At_most
       prelude.Stag.Mode_expr.Constraint.Pointer_free
       prelude.Stag.Mode_expr.Constraint.Row_implicit
       prelude.Stag.Mode_expr.Constraint.Unsized
       prelude.Stag.Mode_expr.Layout_var.Row prelude.Stag.Mode_expr.Layout_var.Ty
       prelude.Stag.Mode_expr.Term.Axis prelude.Stag.Mode_expr.Term.Axis_join
       prelude.Stag.Mode_expr.Term.Const_if_static
       prelude.Stag.Mode_expr.Term.Meet prelude.Stag.Mode_expr.Term.Meet_terms
       prelude.Stag.Mode_expr.Term.Release
       prelude.Stag.Mode_expr.Term.Static_if_const
       prelude.Stag.Mode_expr.Var_bound.At_least
       prelude.Stag.Mode_expr.Var_bound.At_most
       prelude.Stag.Mode_expr.Var_bound.Target.Atoms
       prelude.Stag.Mode_expr.Var_bound.Target.Axis
       prelude.Stag.Mode_expr.Var_bound.Target.Var
       prelude.Stag.Mode_expr.Var_name.Anonymous prelude.Stag.Module_arg.Arg_path
       prelude.Stag.Module_arg.Arg_struct prelude.Stag.Module_expr.Apply
       prelude.Stag.Module_expr.Constrained prelude.Stag.Module_expr.Path
       prelude.Stag.Module_expr.Struct prelude.Stag.Module_expr.Unpack
       prelude.Stag.Module_type.Functor prelude.Stag.Module_type.Path
       prelude.Stag.Module_type.Sig prelude.Stag.Module_type.With
       prelude.Stag.Module_type.Constraint.With_module
       prelude.Stag.Module_type.Constraint.With_type
       prelude.Stag.Module_type.Item.Apply
       prelude.Stag.Module_type.Item.Apply_rest
       prelude.Stag.Module_type.Item.Default_apply
       prelude.Stag.Module_type.Item.Exception
       prelude.Stag.Module_type.Item.Implicit_module
       prelude.Stag.Module_type.Item.Include
       prelude.Stag.Module_type.Item.Include_apply
       prelude.Stag.Module_type.Item.Include_splice
       prelude.Stag.Module_type.Item.Module
       prelude.Stag.Module_type.Item.Module_alias
       prelude.Stag.Module_type.Item.Module_type
       prelude.Stag.Module_type.Item.Type prelude.Stag.Module_type.Item.Val
       prelude.Stag.Pattern.Array prelude.Stag.Pattern.Deref
       prelude.Stag.Pattern.Or prelude.Stag.Toplevel.Apply
       prelude.Stag.Toplevel.Apply_rest prelude.Stag.Toplevel.Attribute
       prelude.Stag.Toplevel.Attributed prelude.Stag.Toplevel.Default_apply
       prelude.Stag.Toplevel.External prelude.Stag.Toplevel.Functor
       prelude.Stag.Toplevel.Implicit_module prelude.Stag.Toplevel.Include_apply
       prelude.Stag.Toplevel.Let_nonrec prelude.Stag.Toplevel.Module_alias
       prelude.Stag.Toplevel.Module_apply prelude.Stag.Toplevel.Module_type
       prelude.Stag.Toplevel.Sealed_module prelude.Stag.Toplevel.Type_nonrec
       prelude.Stag.Type.Kind.Alias prelude.Stag.Type.Kind.Record
       prelude.Stag.Type.Kind.Variant
       prelude.Stag.Type_decl.Kind.Abstract_unsized
       prelude.Stag.Type_decl.Param.Mode prelude.Stag.Type_decl.Param.Unsized_ty
       prelude.Stag.Type_expr.Bounded prelude.Stag.Type_expr.Coroutine
       prelude.Stag.Type_expr.Curried_arrow prelude.Stag.Type_expr.Implicit_arrow
       prelude.Stag.Type_expr.Maybe_mut prelude.Stag.Type_expr.Maybe_present
       prelude.Stag.Type_expr.Package prelude.Stag.Type_expr.Recursive
       prelude.Stag.Type_expr.Unboxed_arrow prelude.Stag.Type_expr.Wildcard
       prelude.Stag.Type_expr.Write_mode prelude.Stag.Type_expr.Arg.Mode
       prelude.Stag.Type_expr.Bound.Assign prelude.Stag.Type_expr.Bound.Equal
       prelude.Stag.Type_expr.Bound.Presence_bound
       prelude.Stag.Type_expr.Bound.Row_bound
       prelude.Stag.Type_expr.Bound_lock.Closure
       prelude.Stag.Type_expr.Bound_lock.Exclave
       prelude.Stag.Type_expr.Bound_lock.Region prelude.Stag.Type_expr.Frame.Type
       prelude.Stag.Type_expr.Frame.Wildcard
       prelude.Stag.Type_expr.Frame_ability.Copy
       prelude.Stag.Type_expr.Frame_ability.Free
       prelude.Stag.Type_expr.Frame_ability.Opaque
       prelude.Stag.Type_expr.Row.Absent prelude.Stag.Type_ref.Path.Prelude
       prelude.Stag.Type_ref.Path.Program))
     (others_same_as_to_value true))
    |}]
;;

let%expect_test "values" =
  let show source =
    print_endline
      (Treewalk.Value.to_string_hum
         (Syntax_value.Program.to_value (parse source)))
  in
  show {|let f (x : int) = `A x|};
  show {|type t['a] = A | B of 'a * t['a]|};
  [%expect
    {|
    Cons (Box.make (Stag.Toplevel.Let ("f", Nil, Cons (Box.make (("x", {`mode = None; `ty = Some (Stag.Type_expr.Con (Stag.Path.Name "int", Nil))}), Nil)), {`mode = None; `ty = None}, Stag.Expr.Poly_variant (Ptr.make ("A", Some (Stag.Expr.Var (Stag.Path.Name "x", {`mode = None; `ty = None}))))), Nil))
    Cons (Box.make (Stag.Toplevel.Type {`kind = Stag.Type_decl.Kind.Variant (Cons (Box.make (("A", Nil), Cons (Box.make (("B", Cons (Box.make (Stag.Type_expr.Var "a", Cons (Box.make (Stag.Type_expr.Con (Stag.Path.Name "t", Cons (Box.make (Stag.Type_expr.Arg.Ty (Stag.Type_expr.Var "a"), Nil))), Nil))))), Nil))))); `name = "t"; `params = Cons (Box.make (Stag.Type_decl.Param.Ty "a", Nil))}, Nil))
    |}]
;;

let%expect_test "nodes are located where given" =
  let loc = Loc.start_of_file (Loc.File.of_string "splice.stag") in
  (match
     Syntax_value.Expr.of_value
       (Syntax_value.Expr.to_value
          (match Parser.expr ~file:"t.stag" "f (x : int)" with
           | Ok expr -> expr
           | Error error -> raise_s [%sexp (error : Parser.Error.t)]))
       ~loc
   with
   | Ok expr -> print_s [%sexp (expr : Syntax.Expr.t)]
   | Error error -> print_error error);
  [%expect
    {|
    ((App ((Var f ()) @ splice.stag:1:0-0)
      ((Var x ((ty ((Con (int @ splice.stag:1:0-0) ()) @ splice.stag:1:0-0)))) @
       splice.stag:1:0-0))
     @ splice.stag:1:0-0)
    |}]
;;

let%expect_test "an update of fields by ref round trips" =
  let at txt = Located.create ~loc:Loc.none txt in
  let expr desc : Syntax.Expr.t = at desc in
  let update =
    expr
      (Record_update
         ( expr (Var (Path (Syntax.Path.name "v"), Syntax.Annot.none))
         , [ ( at
                 (Syntax.Decl_path.resolved
                    (Canonical_name.create
                       (Module_path.of_names Program [ "A"; "N" ])
                       "x"))
             , expr (Lit (Int 1L)) )
           ; at (Syntax.Decl_path.Path (Syntax.Path.name "y")), expr (Lit Unit)
           ] ))
  in
  let value = Syntax_value.Expr.to_value update in
  print_endline (Treewalk.Value.to_string_hum value);
  (match Syntax_value.Expr.of_value value ~loc:Loc.none with
   | Ok update' ->
     print_s [%sexp (update' : Syntax.Expr.t)];
     print_s [%message "" ~equal:(Syntax.Expr.equal update update' : bool)]
   | Error error -> print_error error);
  [%expect
    {|
    Stag.Expr.Record_update (Ptr.make (Stag.Expr.Var (Stag.Path.Name "v", {`mode = None; `ty = None}), Cons (Box.make ((Stag.Path.Ref <field A.N.x>, Stag.Expr.Lit (Stag.Lit.Int 1)), Cons (Box.make ((Stag.Path.Name "y", Stag.Expr.Lit Stag.Lit.Unit), Nil))))))
    (Record_update (Var v ()) ((<A.N.x> (Lit (Int 1))) (y (Lit Unit))))
    (equal true)
    |}]
;;

(* [file], checked and evaluated, and the value of each toplevel by canonical
   name. *)
let eval_values ?(file = "gen.stag") source =
  match
    Driver.check_files
      ~interpreter:Treewalk.interpreter
      ~limits:Source_helpers.limits
      [ { path = file; contents = source } ]
  with
  | Error error -> raise_s [%sexp (error : Driver.Error.t list)]
  | Ok driver ->
    Driver.eval ~limits:Source_helpers.limits driver |> ok_exn;
    fun name ->
      let ident =
        List.find_map_exn (Driver.checked driver).program.sccs ~f:(fun scc ->
          List.find_map scc.members ~f:(fun (member : Typed.Toplevel.t) ->
            Option.some_if
              (Canonical_name.equal
                 (Typed.Toplevel_ident.name member.ident)
                 (Canonical_form.canonical_name name))
              member.ident))
      in
      Treewalk.find
        (Treewalk.of_interpreter (Driver.interpreter driver))
        ~ident:(Typed.Toplevel_ident.to_ident ident)
      |> ok_exn
;;

let generator =
  {|
let arm name = (Stag.Pattern.construct name Nil, Stag.Expr.string name)
let constructor name = (name, Nil)

(* type t = <names>  let to_string x = match x with <name> -> "<name>" ... *)
let enum names =
  Cons (Box.make (
    ( Stag.Toplevel.Type
        {`name = "t"; `params = Nil; `kind = Stag.Type_decl.Kind.Variant (Stag.map constructor names)}
    , Cons (Box.make (
        ( Stag.Toplevel.let_
            "to_string"
            (Cons (Box.make ( ("x", Nil))))
            (Stag.Expr.Match (Ptr.make ( (Stag.Expr.var "x", Stag.map arm names))))
        , Nil ))) )))

let names = Cons (Box.make ( ("Red", Cons (Box.make ( ("Green", Cons (Box.make ( ("Blue", Nil)))))))))
let decls = enum names
let bad = enum (Cons (Box.make ( ("Red", Cons (Box.make ( ("light blue", Nil)))))))
let keyword = Cons (Box.make ( (Stag.Toplevel.let_ "match" Nil (Stag.Expr.var "x"), Nil)))
let bad_path = Cons (Box.make ( (Stag.Toplevel.let_ "x" Nil (Stag.Expr.var "M..y"), Nil)))

(* Shapes the parser does not make itself, eg. a constructor of one tuple. *)
let make e = Stag.Expr.apply (Stag.Expr.var "Ptr.make") (Cons (Box.make ( (e, Nil))))
let pair = Stag.Expr.Tuple (Cons (Box.make ( (Stag.Expr.int 1, Cons (Box.make ( (make (Stag.Expr.construct "D" (Cons (Box.make ( (Stag.Expr.int 2, Nil))))), Nil)))))))
let one_tuple = Stag.Expr.construct "C" (Cons (Box.make ( (pair, Nil))))
let var x = Stag.Pattern.Var x
let pair_pattern = Stag.Pattern.Tuple (Cons (Box.make ( (var "a", Cons (Box.make ( (var "b", Nil)))))))
let first =
  Stag.Expr.Match (Ptr.make (
    ( Stag.Expr.var "one_tuple"
    , Cons (Box.make ( ((Stag.Pattern.construct "C" (Cons (Box.make ( (pair_pattern, Nil)))), Stag.Expr.var "a"), Nil))) )))
let int = Stag.Type_expr.con "int" Nil
let shapes =
  Cons (Box.make (
    ( Stag.Toplevel.Type
        {`name = "t"; `params = Nil; `kind = Stag.Type_decl.Kind.Variant (Cons (Box.make ( (("C", Cons (Box.make ( (Stag.Type_expr.Tuple (Cons (Box.make ( (int, Cons (Box.make ( (Stag.Type_expr.con "ptr" (Cons (Box.make ( (Stag.Type_expr.con "t" Nil, Nil)))), Nil))))))), Nil)))), Cons (Box.make ( (("D", Cons (Box.make ( (int, Nil)))), Nil)))))))}
    , Cons (Box.make (
        ( Stag.Toplevel.let_ "one_tuple" Nil one_tuple
        , Cons (Box.make (
            ( Stag.Toplevel.let_ "first" Nil first
            , Nil ))) ))) )))
|}
;;

let%expect_test "declarations computed by a stag program" =
  let value = eval_values generator "Gen.decls" in
  let program = Syntax_value.Program.of_value value ~loc:Loc.none |> ok_exn in
  print_s [%sexp (program : Syntax.Program.t)];
  Round_trip.program program;
  print_string (Printer.program program);
  [%expect
    {|
    ((Type
      ((name t) (params ()) (kind (Variant ((Red ()) (Green ()) (Blue ()))))))
     (Let to_string () ((x ())) ()
      (Match (Var x ())
       (((Construct Red ()) (Lit (String Red)))
        ((Construct Green ()) (Lit (String Green)))
        ((Construct Blue ()) (Lit (String Blue)))))))
    type t = Red | Green | Blue

    let to_string x =
      match x with
      | Red -> "Red"
      | Green -> "Green"
      | Blue -> "Blue"
    |}];
  (* The generated declarations check, and work, as written. *)
  Source_helpers.run_program
    ~prelude:false
    (program
     @ parse
         {|
let print_all = print_endline (to_string Red); print_endline (to_string Blue)
|}
    );
  [%expect
    {|
    type t = Red | Green | Blue
    val to_string : t -> string
    val print_all : unit
    -- evaluated at compile time
    -- evaluated
    Red
    Blue
    (to_string <fun>)
    (print_all "()")
    |}]
;;

(* Generated syntax is also checked to round trip through [Printer], as it may
   have shapes the parser does not make. *)
let print_program value =
  match Syntax_value.Program.of_value value ~loc:Loc.none with
  | Ok program ->
    print_s [%sexp (program : Syntax.Program.t)];
    Round_trip.program program
  | Error error -> print_error error
;;

let%expect_test "generated syntax the parser does not make" =
  let program =
    Syntax_value.Program.of_value
      (eval_values generator "Gen.shapes")
      ~loc:Loc.none
    |> ok_exn
  in
  print_s (Round_trip.strip_locs [%sexp (program : Syntax.Program.t)]);
  Round_trip.program program;
  print_string (Printer.program program);
  [%expect
    {|
    ((Type
      ((name t) (params ())
       (kind
        (Variant
         ((C ((Tuple ((Con int ()) (Con ptr ((Ty (Con t ()))))))))
          (D ((Con int ()))))))))
     (Let one_tuple () () ()
      (Construct C
       ((Tuple
         ((Lit (Int 1)) (App (Var Ptr.make ()) (Construct D ((Lit (Int 2))))))))))
     (Let first () () ()
      (Match (Var one_tuple ())
       (((Construct C ((Tuple ((Var a) (Var b))))) (Var a ()))))))
    type t = C of (int * ptr[t]) | D of int

    let one_tuple = C ((1, Ptr.make (D 2)))
    let first = match one_tuple with C ((a, b)) -> a
    |}];
  Source_helpers.run_program
    ~prelude:false
    (parse {|[@@@warning "-non-exhaustive"]|} @ program);
  [%expect
    {|
    type t = C of (int * ptr[t]) | D of int
    val one_tuple : t
    val first : int
    -- evaluated at compile time
    -- evaluated
    (one_tuple (C (Tuple 1 (Ptr (D 2)))))
    (first 1)
    |}]
;;

let%expect_test "reflected types print as paths" =
  let value =
    eval_values
      {|
module M = struct type t['a] = A of 'a end
module N = struct type option = Local end
let reflected = Stag.Type.expr (type (option[M.t[int]] * N.option * list[int]))
|}
      "Gen.reflected"
  in
  let ty = Syntax_value.Type_expr.of_value value ~loc:Loc.none |> ok_exn in
  print_s (Round_trip.strip_locs [%sexp (ty : Syntax.Type_expr.t)]);
  print_endline (Printer.type_expr ty);
  Round_trip.type_expr ty;
  [%expect
    {|
    (Tuple
     ((Con <option> ((Ty (Con <Gen.M.t> ((Ty (Con <int> ())))))))
      (Con <Gen.N.option> ()) (Con <list> ((Ty (Con <int> ()))))))
    .option[.Gen.M.t[.int]] * .Gen.N.option * .list[.int]
    |}]
;;

let%expect_test "malformed values" =
  let values = eval_values generator in
  List.iter [ "Gen.bad"; "Gen.keyword"; "Gen.bad_path" ] ~f:(fun name ->
    print_program (values name));
  [%expect
    {|
    Malformed syntax: expected a capitalized identifier, got "light blue", within element 0 > Stag.Toplevel.Type > field `kind > Stag.Type_decl.Kind.Variant > element 1 > component 0
    Malformed syntax: expected a lowercase identifier or _, got "match", within element 0 > Stag.Toplevel.Let argument 0
    Malformed syntax: expected a path, optionally from the root ([.M.x]), of capitalized identifiers ending in a lowercase identifier, got "M..y", within element 0 > Stag.Toplevel.Let argument 4 > Stag.Expr.Var argument 0 > Stag.Path.Name
    |}];
  (* A value of another type, eg. one with constructors of the same names. *)
  let values =
    eval_values
      ~file:"other.stag"
      {|
module Mine = struct type option['a] = None | Some of 'a end
let decls = Cons (Box.make ( (Stag.Toplevel.Let ("x", Nil, Nil, Stag.Annot.none, Stag.Expr.Lit (Stag.Lit.Int 1)), Nil)))
let other = Mine.Some 1
|}
  in
  let other = values "Other.other" in
  let rec replace_none (value : Treewalk.Value.t) : Treewalk.Value.t =
    match value with
    | Construct ({ name; _ }, [])
      when Canonical_name.equal name Prelude_name.none -> other
    | Construct (ref, args) -> Construct (ref, List.map args ~f:replace_none)
    | value -> value
  in
  print_program (replace_none (values "Other.decls"));
  [%expect {| ((Let x () () () (Lit (Int 1)))) |}];
  print_program (Int 1L);
  [%expect {| Malformed syntax: expected list, got 1 |}]
;;

let print_expr value =
  match Syntax_value.Expr.of_value value ~loc:Loc.none with
  | Ok expr ->
    print_s [%sexp (expr : Syntax.Expr.t)];
    Round_trip.expr expr
  | Error error -> print_error error
;;

let%expect_test "malformed values made otherwise" =
  let expr source =
    match Parser.expr ~file:"t.stag" source with
    | Ok expr -> Syntax_value.Expr.to_value expr
    | Error error -> raise_s [%sexp (error : Parser.Error.t)]
  in
  (* [f] applied to the first constructor named [name] in [value]. *)
  let rec edit (value : Treewalk.Value.t) ~name ~f : Treewalk.Value.t =
    match value with
    | Construct (ref, args) when Canonical_name.equal ref.name name ->
      f ref args
    | Construct (ref, args) -> Construct (ref, List.map args ~f:(edit ~name ~f))
    | Tuple values -> Tuple (List.map values ~f:(edit ~name ~f))
    | Poly_record fields -> Poly_record (Map.map fields ~f:(edit ~name ~f))
    | Ptr { cell; path } ->
      Treewalk.Value.ptr
        (edit (Treewalk.Value.load ~cell ~path |> ok_exn) ~name ~f)
    | Box value -> Box (edit value ~name ~f)
    | value -> value
  in
  (* The value a pointer-bearing constructor holds. *)
  let payload (args : Treewalk.Value.t list) ~default =
    match args with
    | [ Ptr { cell; path } ] -> Treewalk.Value.load ~cell ~path |> ok_exn
    | [ Box value ] -> value
    | _ -> default
  in
  (* Wrong arity. *)
  print_expr
    (edit
       (expr "f (g x)")
       ~name:(Canonical_name.prelude [ "Stag"; "Expr" ] "App")
       ~f:(fun ref args ->
         match payload args ~default:(Tuple []) with
         | Tuple [ fn; _ ] ->
           Construct (ref, [ Treewalk.Value.ptr (Tuple [ fn ]) ])
         | _ -> assert false));
  [%expect
    {| Malformed syntax: expected an indirect constructor's tuple, got (Stag.Expr.Var (Stag.Path.Name "f", {`mode = None; `ty = None})) |}];
  (* A wrong payload. *)
  print_expr
    (edit
       (expr "(1, 2)")
       ~name:(Canonical_name.prelude [ "Stag"; "Lit" ] "Int")
       ~f:(fun ref _ -> Construct (ref, [ String "1" ])));
  [%expect
    {| Malformed syntax: expected an int, got "1", within Stag.Expr.Tuple > element 0 > Stag.Expr.Lit > Stag.Lit.Int |}];
  (* A missing record field. *)
  print_expr
    (edit
       (expr ".< .~e >.")
       ~name:(Canonical_name.prelude [ "Stag"; "Expr" ] "Splice")
       ~f:(fun ref args ->
         match payload args ~default:Unit with
         | Poly_record fields ->
           Construct
             ( ref
             , [ Treewalk.Value.ptr (Poly_record (Map.remove fields "subs")) ]
             )
         | _ -> assert false));
  [%expect
    {| Malformed syntax: expected a record with a field `subs, got {`expr = Stag.Expr.Var (Stag.Path.Name "e", {`mode = None; `ty = None})}, within Stag.Expr.Quote > Stag.Expr.Splice |}];
  (* Not a pair. *)
  print_expr
    (edit
       (expr "let f x (y : int) = x in f")
       ~name:Prelude_name.cons
       ~f:(fun ref args ->
         match payload args ~default:Unit with
         | Tuple [ name; rest ] ->
           Construct (ref, [ Box (Treewalk.Value.Tuple [ name; rest; rest ]) ])
         | _ -> assert false));
  [%expect
    {| Malformed syntax: expected a list cell's pair, got (("x", {`mode = None; `ty = None}), Cons (Box.make (("y", {`mode = None; `ty = Some (Stag.Type_expr.Con (Stag.Path.Name "int", Nil))}), Nil)), Cons (Box.make (("y", {`mode = None; `ty = Some (Stag.Type_expr.Con (Stag.Path.Name "int", Nil))}), Nil))), within Stag.Expr.Let argument 2 |}];
  (* A list ending in something else. *)
  print_expr
    (edit (expr "(a, b, c)") ~name:Prelude_name.nil ~f:(fun _ _ -> Unit));
  [%expect
    {| Malformed syntax: expected list, got (), within Stag.Expr.Tuple |}]
;;

let%expect_test "names" =
  let at txt = Located.create ~loc:Loc.none txt in
  let expr desc : Syntax.Expr.t = at desc in
  let ty desc : Syntax.Type_expr.t = at desc in
  let unit = expr (Lit Unit) in
  let of_expr f name =
    Syntax_value.Expr.of_value
      (Syntax_value.Expr.to_value (f name))
      ~loc:Loc.none
    |> Result.ignore_m
  in
  let of_type f name =
    Syntax_value.Type_expr.of_value
      (Syntax_value.Type_expr.to_value (f name))
      ~loc:Loc.none
    |> Result.ignore_m
  in
  let of_toplevel f name =
    Syntax_value.Toplevel.of_value
      (Syntax_value.Toplevel.to_value (f name))
      ~loc:Loc.none
    |> Result.ignore_m
  in
  (* Each position, by the syntax with the name there. *)
  let positions =
    [ ( "pattern"
      , of_expr (fun name ->
          expr (Match (unit, [ at (Syntax.Pattern.Var name), unit ]))) )
    ; ( "let"
      , of_expr (fun name ->
          expr
            (Let
               ( Syntax.Binder.Name (at name)
               , []
               , []
               , Syntax.Annot.none
               , unit
               , unit ))) )
    ; ( "param"
      , of_expr (fun name ->
          expr
            (Let
               ( Syntax.Binder.Name (at "f")
               , []
               , [ Syntax.Binder.Name (at name), Syntax.Annot.none ]
               , Syntax.Annot.none
               , unit
               , unit ))) )
    ; ( "module"
      , of_toplevel (fun name -> at (Syntax.Toplevel.Module (at name, []))) )
    ; ( "type"
      , of_toplevel (fun name ->
          at
            (Syntax.Toplevel.Type
               { name = at name; params = []; kind = Abstract; nonrec_ = false }))
      )
    ; "label", of_expr (fun name -> expr (Poly_variant (at name, None)))
    ; "tyvar", of_type (fun name -> ty (Var name))
    ; ( "context"
      , of_type (fun name ->
          ty
            (Code
               { inner = ty (Tuple [])
               ; context =
                   at
                     (Syntax.Type_expr.Extend
                        (at name, ty (Tuple []), at Syntax.Type_expr.Empty))
               })) )
    ; ( "subs"
      , of_expr (fun name ->
          expr (Splice { expr = unit; subs = Some [ at name, None ] })) )
    ; ( "var path"
      , of_expr (fun name ->
          expr
            (Var (Path (Syntax.Path.of_list_exn [ name ]), Syntax.Annot.none)))
      )
    ; ( "con path"
      , of_expr (fun name ->
          expr
            (Construct
               ( at (Syntax.Decl_path.Path (Syntax.Path.of_list_exn [ name ]))
               , [] ))) )
    ]
  in
  let texts =
    [ "x"
    ; "x'"
    ; "_x"
    ; "_"
    ; "match"
    ; "X"
    ; "X'"
    ; "M.x"
    ; "M.X"
    ; "M..x"
    ; "M."
    ; ".x"
    ; ""
    ; " x"
    ; "x "
    ; "x (* c *)"
    ; "x y"
    ; "'a"
    ; "`A"
    ; "_a"
    ; "a'"
    ]
  in
  let width =
    List.fold texts ~init:0 ~f:(fun width text ->
      max width (String.length (sprintf "%S" text)))
  in
  printf "%*s" width "";
  List.iter positions ~f:(fun (position, _) -> printf " %s" position);
  print_endline "";
  List.iter texts ~f:(fun text ->
    printf "%-*s" width (sprintf "%S" text);
    List.iter positions ~f:(fun (position, of_name) ->
      printf
        " %*s"
        (String.length position)
        (if Result.is_ok (of_name text) then "ok" else "-"));
    print_endline "");
  [%expect
    {|
                pattern let param module type label tyvar context subs var path con path
    "x"              ok  ok    ok      -   ok    ok    ok      ok   ok       ok        -
    "x'"             ok  ok    ok      -   ok    ok     -      ok   ok       ok        -
    "_x"             ok  ok    ok      -   ok    ok     -      ok   ok       ok        -
    "_"               -  ok    ok      -    -    ok     -       -    -        -        -
    "match"           -   -     -      -    -    ok    ok       -    -        -        -
    "X"               -   -     -     ok    -    ok    ok       -    -        -       ok
    "X'"              -   -     -     ok    -    ok     -       -    -        -       ok
    "M.x"             -   -     -      -    -     -     -       -    -       ok        -
    "M.X"             -   -     -      -    -     -     -       -    -        -       ok
    "M..x"            -   -     -      -    -     -     -       -    -        -        -
    "M."              -   -     -      -    -     -     -       -    -        -        -
    ".x"              -   -     -      -    -     -     -       -    -       ok        -
    ""                -   -     -      -    -     -     -       -    -        -        -
    " x"              -   -     -      -    -     -     -       -    -        -        -
    "x "              -   -     -      -    -     -     -       -    -        -        -
    "x (* c *)"       -   -     -      -    -     -     -       -    -        -        -
    "x y"             -   -     -      -    -     -     -       -    -        -        -
    "'a"              -   -     -      -    -     -     -       -    -        -        -
    "`A"              -   -     -      -    -     -     -       -    -        -        -
    "_a"             ok  ok    ok      -   ok    ok     -      ok   ok       ok        -
    "a'"             ok  ok    ok      -   ok    ok     -      ok   ok       ok        -
    |}];
  (* Each says what it expected. *)
  List.iter positions ~f:(fun (position, of_name) ->
    match of_name "x y" with
    | Ok () -> printf "%s: ok\n" position
    | Error error -> printf "%s: %s\n" position (Error.to_string_hum error));
  [%expect
    {|
    pattern: Malformed syntax: expected a lowercase identifier, got "x y", within Stag.Expr.Match argument 1 > element 0 > component 0 > Stag.Pattern.Var
    let: Malformed syntax: expected a lowercase identifier or _, got "x y", within Stag.Expr.Let argument 0
    param: Malformed syntax: expected a lowercase identifier or _, got "x y", within Stag.Expr.Let argument 2 > element 0 > component 0
    module: Malformed syntax: expected a capitalized identifier, got "x y", within Stag.Toplevel.Module argument 0
    type: Malformed syntax: expected a type name, got "x y", within Stag.Toplevel.Type > field `name
    label: Malformed syntax: expected a label, got "x y", within Stag.Expr.Poly_variant argument 0
    tyvar: Malformed syntax: expected a type variable name, got "x y", within Stag.Type_expr.Var
    context: Malformed syntax: expected a lowercase identifier, got "x y", within Stag.Type_expr.Code > field `context > Stag.Type_expr.Row.Extend argument 0
    subs: Malformed syntax: expected a lowercase identifier, got "x y", within Stag.Expr.Splice > field `subs > element 0 > component 0
    var path: Malformed syntax: expected a path, optionally from the root ([.M.x]), of capitalized identifiers ending in a lowercase identifier, got "x y", within Stag.Expr.Var argument 0 > Stag.Path.Name
    con path: Malformed syntax: expected a path, optionally from the root ([.M.x]), of capitalized identifiers ending in a capitalized identifier, got "x y", within Stag.Expr.Construct argument 0 > Stag.Path.Name
    |}]
;;

let%expect_test "shapes" =
  let at txt = Located.create ~loc:Loc.none txt in
  let unit : Syntax.Expr.t = at (Syntax.Expr.Lit Unit) in
  let int_ty : Syntax.Type_expr.t =
    at
      (Syntax.Type_expr.Con
         (at (Syntax.Decl_path.Path (Syntax.Path.name "int")), []))
  in
  let any : Syntax.Pattern.t = at Syntax.Pattern.Any in
  let show ~to_value ~of_value sexp_of x =
    match of_value (to_value x) ~loc:Loc.none with
    | Ok x -> print_s (sexp_of x)
    | Error error -> print_error error
  in
  let expr =
    show
      ~to_value:Syntax_value.Expr.to_value
      ~of_value:Syntax_value.Expr.of_value
      Syntax.Expr.sexp_of_t
  in
  let pattern p =
    show
      ~to_value:Syntax_value.Pattern.to_value
      ~of_value:Syntax_value.Pattern.of_value
      Syntax.Pattern.sexp_of_t
      p
  in
  let type_expr =
    show
      ~to_value:Syntax_value.Type_expr.to_value
      ~of_value:Syntax_value.Type_expr.of_value
      Syntax.Type_expr.sexp_of_t
  in
  let type_decl =
    show
      ~to_value:Syntax_value.Type_decl.to_value
      ~of_value:Syntax_value.Type_decl.of_value
      Syntax.Type_decl.sexp_of_t
  in
  List.iter
    [ []; [ unit ]; [ unit; unit ] ]
    ~f:(fun es -> expr (at (Syntax.Expr.Tuple es)));
  [%expect
    {|
    Malformed syntax: expected at least two components, got Nil, within Stag.Expr.Tuple
    Malformed syntax: expected at least two components, got Cons (Box.make (Stag.Expr.Lit Stag.Lit.Unit, Nil)), within Stag.Expr.Tuple
    (Tuple ((Lit Unit) (Lit Unit)))
    |}];
  List.iter
    [ []; [ any ]; [ any; any ] ]
    ~f:(fun ps -> pattern (at (Syntax.Pattern.Tuple ps)));
  [%expect
    {|
    Malformed syntax: expected at least two components, got Nil, within Stag.Pattern.Tuple
    Malformed syntax: expected at least two components, got Cons (Box.make (Stag.Pattern.Any, Nil)), within Stag.Pattern.Tuple
    (Tuple (Any Any))
    |}];
  List.iter
    [ []; [ int_ty ]; [ int_ty; int_ty ] ]
    ~f:(fun ts -> type_expr (at (Syntax.Type_expr.Tuple ts)));
  [%expect
    {|
    (Tuple ())
    Malformed syntax: expected no components or at least two, got Cons (Box.make (Stag.Type_expr.Con (Stag.Path.Name "int", Nil), Nil)), within Stag.Type_expr.Tuple
    (Tuple ((Con int ()) (Con int ())))
    |}];
  expr (at (Syntax.Expr.Record []));
  pattern (at (Syntax.Pattern.Record []));
  type_decl { name = at "t"; params = []; kind = Record []; nonrec_ = false };
  [%expect
    {|
    Malformed syntax: expected at least one field, got Nil, within Stag.Expr.Record
    Malformed syntax: expected at least one field, got Nil, within Stag.Pattern.Record
    Malformed syntax: expected at least one field, got Nil, within field `kind > Stag.Type_decl.Kind.Record
    |}]
;;

let%expect_test "modes and modalities only where the parser puts them" =
  let at txt = Located.create ~loc:Loc.none txt in
  let int : Syntax.Type_expr.t =
    at
      (Syntax.Type_expr.Con
         (at (Syntax.Decl_path.Path (Syntax.Path.name "int")), []))
  in
  let local = at (Syntax.Mode_expr.Atoms [ Local ]) in
  let moded ty = at (Syntax.Type_expr.Moded (ty, local)) in
  let global ty =
    at (Syntax.Type_expr.Modality (ty, at (Syntax.Mode_expr.Atoms [ Global ])))
  in
  let arrow a b = at (Syntax.Type_expr.Arrow (a, b)) in
  let show ~to_value ~of_value print x =
    match of_value (to_value x) ~loc:Loc.none with
    | Ok x -> print_endline (print x)
    | Error error -> print_error error
  in
  let type_expr =
    show
      ~to_value:Syntax_value.Type_expr.to_value
      ~of_value:Syntax_value.Type_expr.of_value
      (fun ty -> Printer.type_expr ty)
  in
  let program =
    show
      ~to_value:Syntax_value.Program.to_value
      ~of_value:Syntax_value.Program.of_value
      (fun program -> Printer.program program)
  in
  let var annot : Syntax.Program.t =
    [ at
        (Syntax.Toplevel.Let
           ( at "v"
           , []
           , []
           , Syntax.Annot.none
           , at
               (Syntax.Expr.Var
                  (Syntax.Decl_path.Path (Syntax.Path.name "x"), annot)) ))
    ]
  in
  let type_decl (kind : Syntax.Type_decl.Kind.t) : Syntax.Program.t =
    [ at
        (Syntax.Toplevel.Type
           { name = at "t"; params = []; kind; nonrec_ = false })
    ]
  in
  type_expr (arrow (moded int) (moded int));
  type_expr (arrow (arrow (moded int) int) (moded (arrow int int)));
  type_expr (at (Syntax.Type_expr.Tuple [ moded int; int ]));
  type_expr (arrow (global int) int);
  type_expr (moded int);
  type_expr (arrow (moded (moded int)) int);
  type_expr (global int);
  [%expect
    {|
    int @ local -> int @ local
    (int @ local -> int) -> (int -> int) @ local
    Malformed syntax: expected a type without a mode: a mode is only on a function type's argument or result, a code type's value, or a context entry, got Stag.Type_expr.Moded (Ptr.make (Stag.Type_expr.Con (Stag.Path.Name "int", Nil), Stag.Mode_expr.Atoms (Cons (Box.make (Stag.Mode_expr.Atom.Local, Nil))))), within Stag.Type_expr.Tuple > element 0
    Malformed syntax: expected a type without a modality: a modality is only on a type argument, a record field or a constructor's argument, as in [ptr[t @@ external]], got Stag.Type_expr.Modality (Ptr.make (Stag.Type_expr.Con (Stag.Path.Name "int", Nil), Stag.Mode_expr.Atoms (Cons (Box.make (Stag.Mode_expr.Atom.Global, Nil))))), within Stag.Type_expr.Arrow argument 0
    Malformed syntax: expected a type without a mode: a mode is only on a function type's argument or result, a code type's value, or a context entry, got Stag.Type_expr.Moded (Ptr.make (Stag.Type_expr.Con (Stag.Path.Name "int", Nil), Stag.Mode_expr.Atoms (Cons (Box.make (Stag.Mode_expr.Atom.Local, Nil)))))
    Malformed syntax: expected a type without a mode: a mode is only on a function type's argument or result, a code type's value, or a context entry, got Stag.Type_expr.Moded (Ptr.make (Stag.Type_expr.Con (Stag.Path.Name "int", Nil), Stag.Mode_expr.Atoms (Cons (Box.make (Stag.Mode_expr.Atom.Local, Nil))))), within Stag.Type_expr.Arrow argument 0 > Stag.Type_expr.Moded argument 0
    Malformed syntax: expected a type without a modality: a modality is only on a type argument, a record field or a constructor's argument, as in [ptr[t @@ external]], got Stag.Type_expr.Modality (Ptr.make (Stag.Type_expr.Con (Stag.Path.Name "int", Nil), Stag.Mode_expr.Atoms (Cons (Box.make (Stag.Mode_expr.Atom.Global, Nil)))))
    |}];
  program (var { ty = Some (moded int); mode = None });
  program (var { ty = Some (moded int); mode = Some local });
  program (var { ty = Some (arrow int (moded int)); mode = Some local });
  [%expect
    {|
    Malformed syntax: expected a type without a mode: a mode is only on a function type's argument or result, a code type's value, or a context entry, got Stag.Type_expr.Moded (Ptr.make (Stag.Type_expr.Con (Stag.Path.Name "int", Nil), Stag.Mode_expr.Atoms (Cons (Box.make (Stag.Mode_expr.Atom.Local, Nil))))), within element 0 > Stag.Toplevel.Let argument 4 > Stag.Expr.Var argument 1 > field `ty
    Malformed syntax: expected a type without a mode: a mode is only on a function type's argument or result, a code type's value, or a context entry, got Stag.Type_expr.Moded (Ptr.make (Stag.Type_expr.Con (Stag.Path.Name "int", Nil), Stag.Mode_expr.Atoms (Cons (Box.make (Stag.Mode_expr.Atom.Local, Nil))))), within element 0 > Stag.Toplevel.Let argument 4 > Stag.Expr.Var argument 1 > field `ty
    let v = (x : (int -> int @ local) @ local)
    |}];
  program (type_decl (Record [ at "x", global (arrow (moded int) int) ]));
  program (type_decl (Record [ at "x", global (global int) ]));
  program (type_decl (Record [ at "x", moded int ]));
  program (type_decl (Variant [ at "A", [ global int; int ] ]));
  program (type_decl (Variant [ at "A", [ moded int ] ]));
  program (type_decl (Alias (global int)));
  program (type_decl (Alias (moded int)));
  program [ at (Syntax.Toplevel.Exception (at "E", [ global int ])) ];
  [%expect
    {|
    type t = {x : (int @ local -> int) @@ global}

    Malformed syntax: expected a type without a modality: a modality is only on a type argument, a record field or a constructor's argument, as in [ptr[t @@ external]], got Stag.Type_expr.Modality (Ptr.make (Stag.Type_expr.Con (Stag.Path.Name "int", Nil), Stag.Mode_expr.Atoms (Cons (Box.make (Stag.Mode_expr.Atom.Global, Nil))))), within element 0 > Stag.Toplevel.Type > field `kind > Stag.Type_decl.Kind.Record > element 0 > component 1 > Stag.Type_expr.Modality argument 0
    Malformed syntax: expected a type without a mode: a mode is only on a function type's argument or result, a code type's value, or a context entry, got Stag.Type_expr.Moded (Ptr.make (Stag.Type_expr.Con (Stag.Path.Name "int", Nil), Stag.Mode_expr.Atoms (Cons (Box.make (Stag.Mode_expr.Atom.Local, Nil))))), within element 0 > Stag.Toplevel.Type > field `kind > Stag.Type_decl.Kind.Record > element 0 > component 1
    type t = A of int @@ global * int

    Malformed syntax: expected a type without a mode: a mode is only on a function type's argument or result, a code type's value, or a context entry, got Stag.Type_expr.Moded (Ptr.make (Stag.Type_expr.Con (Stag.Path.Name "int", Nil), Stag.Mode_expr.Atoms (Cons (Box.make (Stag.Mode_expr.Atom.Local, Nil))))), within element 0 > Stag.Toplevel.Type > field `kind > Stag.Type_decl.Kind.Variant > element 0 > component 1 > element 0
    Malformed syntax: expected a type without a modality: a modality is only on a type argument, a record field or a constructor's argument, as in [ptr[t @@ external]], got Stag.Type_expr.Modality (Ptr.make (Stag.Type_expr.Con (Stag.Path.Name "int", Nil), Stag.Mode_expr.Atoms (Cons (Box.make (Stag.Mode_expr.Atom.Global, Nil))))), within element 0 > Stag.Toplevel.Type > field `kind > Stag.Type_decl.Kind.Alias
    Malformed syntax: expected a type without a mode: a mode is only on a function type's argument or result, a code type's value, or a context entry, got Stag.Type_expr.Moded (Ptr.make (Stag.Type_expr.Con (Stag.Path.Name "int", Nil), Stag.Mode_expr.Atoms (Cons (Box.make (Stag.Mode_expr.Atom.Local, Nil))))), within element 0 > Stag.Toplevel.Type > field `kind > Stag.Type_decl.Kind.Alias
    Malformed syntax: expected a type without a modality: a modality is only on a type argument, a record field or a constructor's argument, as in [ptr[t @@ external]], got Stag.Type_expr.Modality (Ptr.make (Stag.Type_expr.Con (Stag.Path.Name "int", Nil), Stag.Mode_expr.Atoms (Cons (Box.make (Stag.Mode_expr.Atom.Global, Nil))))), within element 0 > Stag.Toplevel.Exception argument 1 > element 0
    |}];
  let m = at (Syntax.Mode_expr.Var (Named "m")) in
  let constrained ?(lower = m) ?(upper = local) ty =
    at
      (Syntax.Type_expr.Constrained
         (ty, [ Submode { lower = Mode lower; upper = Mode upper } ]))
  in
  program (var { ty = Some (constrained int); mode = Some m });
  program (var { ty = Some (constrained ~lower:local int); mode = None });
  program (var { ty = Some (arrow int (constrained int)); mode = None });
  program
    (var
       { ty = Some (at (Syntax.Type_expr.Constrained (int, []))); mode = None });
  type_expr (constrained int);
  program (type_decl (Alias (constrained int)));
  [%expect
    {|
    let v = (x : int @ 'm with 'm <= local)

    Malformed syntax: expected a well-formed mode constraint (a mode constraint relates a mode variable, as in `'m <= 'n` or `'m <= portable`), got Stag.Mode_expr.Constraint.Submode (Ptr.make (Stag.Mode_expr.Term.Mode (Stag.Mode_expr.Atoms (Cons (Box.make (Stag.Mode_expr.Atom.Local, Nil)))), Stag.Mode_expr.Term.Mode (Stag.Mode_expr.Atoms (Cons (Box.make (Stag.Mode_expr.Atom.Local, Nil)))))), within element 0 > Stag.Toplevel.Let argument 4 > Stag.Expr.Var argument 1 > field `ty > Stag.Type_expr.Constrained argument 1 > element 0
    Malformed syntax: expected a type without mode constraints: they are only on an annotation's type, got Stag.Type_expr.Constrained (Ptr.make (Stag.Type_expr.Con (Stag.Path.Name "int", Nil), Cons (Box.make (Stag.Mode_expr.Constraint.Submode (Ptr.make (Stag.Mode_expr.Term.Mode (Stag.Mode_expr.Var (Stag.Mode_expr.Var_name.Named "m")), Stag.Mode_expr.Term.Mode (Stag.Mode_expr.Atoms (Cons (Box.make (Stag.Mode_expr.Atom.Local, Nil)))))), Nil)))), within element 0 > Stag.Toplevel.Let argument 4 > Stag.Expr.Var argument 1 > field `ty > Stag.Type_expr.Arrow argument 1
    Malformed syntax: expected at least one mode constraint, got Stag.Type_expr.Constrained (Ptr.make (Stag.Type_expr.Con (Stag.Path.Name "int", Nil), Nil)), within element 0 > Stag.Toplevel.Let argument 4 > Stag.Expr.Var argument 1 > field `ty
    Malformed syntax: expected a type without mode constraints: they are only on an annotation's type, got Stag.Type_expr.Constrained (Ptr.make (Stag.Type_expr.Con (Stag.Path.Name "int", Nil), Cons (Box.make (Stag.Mode_expr.Constraint.Submode (Ptr.make (Stag.Mode_expr.Term.Mode (Stag.Mode_expr.Var (Stag.Mode_expr.Var_name.Named "m")), Stag.Mode_expr.Term.Mode (Stag.Mode_expr.Atoms (Cons (Box.make (Stag.Mode_expr.Atom.Local, Nil)))))), Nil))))
    Malformed syntax: expected a type without mode constraints: they are only on an annotation's type, got Stag.Type_expr.Constrained (Ptr.make (Stag.Type_expr.Con (Stag.Path.Name "int", Nil), Cons (Box.make (Stag.Mode_expr.Constraint.Submode (Ptr.make (Stag.Mode_expr.Term.Mode (Stag.Mode_expr.Var (Stag.Mode_expr.Var_name.Named "m")), Stag.Mode_expr.Term.Mode (Stag.Mode_expr.Atoms (Cons (Box.make (Stag.Mode_expr.Atom.Local, Nil)))))), Nil)))), within element 0 > Stag.Toplevel.Type > field `kind > Stag.Type_decl.Kind.Alias
    |}]
;;

(* Shapes accepted as meaningful, though the parser can't produce most. *)
let%expect_test "shapes left to the typechecker" =
  let values =
    eval_values
      {|
let unit = Stag.Type_expr.con "unit" Nil
let int = Stag.Type_expr.con "int" Nil
let decls =
  Cons (Box.make ( (Stag.Toplevel.Type {`name = "void"; `params = Nil; `kind = Stag.Type_decl.Kind.Variant Nil},
  Cons (Box.make ( (Stag.Toplevel.Type {`name = "pair"; `params = Nil;
     `kind = Stag.Type_decl.Kind.Variant (Cons (Box.make ( (("P", Cons (Box.make ( (Stag.Type_expr.Tuple (Cons (Box.make ( (int, Cons (Box.make ( (int, Nil))))))), Nil)))), Nil))))},
  Cons (Box.make ( (Stag.Toplevel.Let ("absurd", Nil, Cons (Box.make ( (("v", Stag.Annot.ty (Stag.Type_expr.con "void" Nil)), Nil))), Stag.Annot.ty int,
     Stag.Expr.Match (Ptr.make ( (Stag.Expr.var "v", Nil)))),
  Cons (Box.make ( (Stag.Toplevel.let_ "p" Nil
     (Stag.Expr.construct "P" (Cons (Box.make ( (Stag.Expr.Tuple (Cons (Box.make ( (Stag.Expr.int 1, Cons (Box.make ( (Stag.Expr.int 2, Nil))))))), Nil))))),
  Cons (Box.make ( (Stag.Toplevel.let_ "first" (Cons (Box.make ( ("p", Nil))))
     (Stag.Expr.Match (Ptr.make ( (Stag.Expr.var "p", Cons (Box.make ( ((Stag.Pattern.construct "P" (Cons (Box.make ( (Stag.Pattern.Var "q", Nil)))), Stag.Expr.var "q"), Nil))))))),
  Cons (Box.make ( (Stag.Toplevel.let_ "extended" Nil (Stag.Expr.Poly_extend (Ptr.make ( (Nil, Stag.Expr.Poly_record (Cons (Box.make ( (("x", Stag.Expr.int 1), Nil)))))))),
  Cons (Box.make ( (Stag.Toplevel.let_ "updated" Nil (Stag.Expr.Poly_update (Ptr.make ( (Stag.Expr.var "extended", Nil)))),
  Nil)))))))))))))))))))))
|}
  in
  let program =
    Syntax_value.Program.of_value (values "Gen.decls") ~loc:Loc.none |> ok_exn
  in
  print_s [%sexp (program : Syntax.Program.t)];
  [%expect
    {|
    ((Type ((name void) (params ()) (kind (Variant ()))))
     (Type
      ((name pair) (params ())
       (kind (Variant ((P ((Tuple ((Con int ()) (Con int ()))))))))))
     (Let absurd () ((v ((ty (Con void ()))))) ((ty (Con int ())))
      (Match (Var v ()) ()))
     (Let p () () () (Construct P ((Tuple ((Lit (Int 1)) (Lit (Int 2)))))))
     (Let first () ((p ())) ()
      (Match (Var p ()) (((Construct P ((Var q))) (Var q ())))))
     (Let extended () () () (Poly_extend () (Poly_record ((x (Lit (Int 1)))))))
     (Let updated () () () (Poly_update (Var extended ()) ())))
    |}];
  Source_helpers.run_program
    ~prelude:false
    (program
     @ parse
         {|let both = match first p with (a, b) -> print_int (Int.add a b); print_endline ""|}
    );
  [%expect
    {|
    type void = |
    type pair = P of (int * int)
    val absurd : void -> int
    val p : pair
    val first : pair -> int * int
    val extended : {`x : int}
    val updated : {`x : int}
    val both : unit
    -- evaluated at compile time
    -- evaluated
    3
    (absurd <fun>)
    (p (P (Tuple 1 2)))
    (first <fun>)
    (extended ((x 1)))
    (updated ((x 1)))
    (both "()")
    |}];
  (* A match of no arms is only of an empty type. *)
  Source_helpers.run_program
    ~prelude:false
    (program
     @ [ Located.create
           ~loc:Loc.none
           (Syntax.Toplevel.Let
              ( Located.create ~loc:Loc.none "bad"
              , []
              , []
              , Syntax.Annot.none
              , Located.create
                  ~loc:Loc.none
                  (Syntax.Expr.Match
                     ( Located.create
                         ~loc:Loc.none
                         (Syntax.Expr.Var
                            (Path (Syntax.Path.name "p"), Syntax.Annot.none))
                     , [] )) ))
       ]);
  [%expect {| (Non_exhaustive_match _) |}]
;;

let%expect_test "negative int literals" =
  let values =
    eval_values
      {|
let decls = Cons (Box.make ( (Stag.Toplevel.let_ "minus_one" Nil (Stag.Expr.int (Int.neg 1)), Nil)))
|}
  in
  let program =
    Syntax_value.Program.of_value (values "Gen.decls") ~loc:Loc.none |> ok_exn
  in
  print_s [%sexp (program : Syntax.Program.t)];
  [%expect {| ((Let minus_one () () () (Lit (Int -1)))) |}];
  Source_helpers.run_program
    ~prelude:false
    (program @ parse {|let printed = print_int minus_one; print_endline ""|});
  [%expect
    {|
    val minus_one : int
    val printed : unit
    -- evaluated at compile time
    -- evaluated
    -1
    (minus_one -1)
    (printed "()")
    |}]
;;

let%expect_test "prelude helpers" =
  let values =
    eval_values
      {|
let int = Stag.Type_expr.con "int" Nil
let types =
  Cons (Box.make ( (Stag.Type_expr.tuple Nil,
  Cons (Box.make ( (Stag.Type_expr.tuple (Cons (Box.make ( (int, Nil)))),
  Cons (Box.make ( (Stag.Type_expr.tuple (Cons (Box.make ( (int, Cons (Box.make ( (int, Nil))))))),
  Cons (Box.make ( (Stag.Type_expr.con "list" (Cons (Box.make ( (int, Nil)))), Nil))))))))))))
let patterns =
  Cons (Box.make ( (Stag.Pattern.tuple Nil,
  Cons (Box.make ( (Stag.Pattern.tuple (Cons (Box.make ( (Stag.Pattern.Any, Nil)))),
  Cons (Box.make ( (Stag.Pattern.tuple (Cons (Box.make ( (Stag.Pattern.Var "a", Cons (Box.make ( (Stag.Pattern.Var "b", Nil))))))), Nil)))))))))
let one = Stag.Expr.int 1
let exprs =
  Cons (Box.make ( (Stag.Expr.tuple Nil,
  Cons (Box.make ( (Stag.Expr.tuple (Cons (Box.make ( (one, Nil)))),
  Cons (Box.make ( (Stag.Expr.tuple (Cons (Box.make ( (one, Cons (Box.make ( (Stag.Expr.string "s", Nil))))))),
  Cons (Box.make ( (Stag.Expr.apply (Stag.Expr.var "f") Nil,
  Cons (Box.make ( (Stag.Expr.apply (Stag.Expr.var "f") (Cons (Box.make ( (one, Cons (Box.make ( (Stag.Expr.var "x", Nil))))))), Nil)))))))))))))))
let decls =
  Cons (Box.make ( (Stag.Toplevel.let_ "add" (Cons (Box.make ( ("x", Cons (Box.make ( ("y", Nil)))))))
    (Stag.Expr.apply (Stag.Expr.var "Int.add") (Cons (Box.make ( (Stag.Expr.var "x", Cons (Box.make ( (Stag.Expr.var "y", Nil)))))))),
  Cons (Box.make ( (Stag.Toplevel.let_ "seven" Nil
    (Stag.Expr.let_ "double" (Cons (Box.make ( ("n", Nil))))
       (Stag.Expr.apply (Stag.Expr.var "add") (Cons (Box.make ( (Stag.Expr.var "n", Cons (Box.make ( (Stag.Expr.var "n", Nil))))))))
       (Stag.Expr.Match (Ptr.make ( (Stag.Expr.tuple (Cons (Box.make ( (Stag.Expr.int 3, Cons (Box.make ( (one, Nil))))))),
          Cons (Box.make ( ((Stag.Pattern.tuple (Cons (Box.make ( (Stag.Pattern.Var "a", Cons (Box.make ( (Stag.Pattern.Var "b", Nil))))))),
                      Stag.Expr.apply (Stag.Expr.var "add") (Cons (Box.make ( (Stag.Expr.App (Ptr.make ( (Stag.Expr.var "double", Stag.Expr.var "a"))), Cons (Box.make ( (Stag.Expr.var "b", Nil)))))))),
                     Nil)))))))),
  Nil))))))
|}
  in
  let each of_value sexp_of name =
    let rec elements (value : Treewalk.Value.t) =
      match value with
      | Construct ({ name; _ }, [ Box cell ])
        when Canonical_name.equal name Prelude_name.cons ->
        (match cell with
         | Tuple [ x; rest ] -> x :: elements rest
         | _ -> [])
      | _ -> []
    in
    List.iter
      (elements (values name))
      ~f:(fun value ->
        match of_value value ~loc:Loc.none with
        | Ok x -> print_s (sexp_of x)
        | Error error -> print_error error)
  in
  each Syntax_value.Type_expr.of_value Syntax.Type_expr.sexp_of_t "Gen.types";
  [%expect
    {|
    (Con unit ())
    (Con int ())
    (Tuple ((Con int ()) (Con int ())))
    (Con list ((Ty (Con int ()))))
    |}];
  each Syntax_value.Pattern.of_value Syntax.Pattern.sexp_of_t "Gen.patterns";
  [%expect {|
    (Lit Unit)
    Any
    (Tuple ((Var a) (Var b)))
    |}];
  each Syntax_value.Expr.of_value Syntax.Expr.sexp_of_t "Gen.exprs";
  [%expect
    {|
    (Lit Unit)
    (Lit (Int 1))
    (Tuple ((Lit (Int 1)) (Lit (String s))))
    (Var f ())
    (App (App (Var f ()) (Lit (Int 1))) (Var x ()))
    |}];
  let program =
    Syntax_value.Program.of_value (values "Gen.decls") ~loc:Loc.none |> ok_exn
  in
  print_s [%sexp (program : Syntax.Program.t)];
  [%expect
    {|
    ((Let add () ((x ()) (y ())) ()
      (App (App (Var Int.add ()) (Var x ())) (Var y ())))
     (Let seven () () ()
      (Let double () ((n ())) () (App (App (Var add ()) (Var n ())) (Var n ()))
       (Match (Tuple ((Lit (Int 3)) (Lit (Int 1))))
        (((Tuple ((Var a) (Var b)))
          (App (App (Var add ()) (App (Var double ()) (Var a ()))) (Var b ()))))))))
    |}];
  Source_helpers.run_program
    ~prelude:false
    (program @ parse {|let printed = print_int seven; print_endline ""|});
  [%expect
    {|
    val add : int -> int -> int
    val seven : int
    val printed : unit
    -- evaluated at compile time
    -- evaluated
    7
    (add <fun>)
    (seven 7)
    (printed "()")
    |}]
;;

let%expect_test "mode syntax round trips through values" =
  let decls =
    eval_values
      {|
let decls = .< struct
  type r = { x : int @@ global; y : int }
  type t = A of int @@ global * int
  let f (x @ local) (y : int @ 'm) : int @ global portable = exclave_ stack_ (x, y)
  let g (h : int @ local -> int @ 'm) = h 1 [@nontail]
  let annotated = (f : int @ local -> int -> int * int)
  let var = (g @ local)
  let app = (g 1 : int @ local)
  let mut counter : int @ static = 0
  let h (x : int @ 'm with 'm <= portable) : int @ 'n with 'm <= 'n and 'n <= nonportable = x
end >.
|}
      "Gen.decls"
  in
  print_program decls;
  (match Syntax_value.Program.of_value decls ~loc:Loc.none with
   | Ok program -> print_string (Printer.program program)
   | Error error -> print_error error);
  [%expect
    {|
    ((Type
      ((name r) (params ())
       (kind
        (Record ((x (Modality (Con int ()) (Atoms (Global)))) (y (Con int ())))))))
     (Type
      ((name t) (params ())
       (kind
        (Variant ((A ((Modality (Con int ()) (Atoms (Global))) (Con int ()))))))))
     (Let f ()
      ((x ((mode (Atoms (Local)))))
       (y ((ty (Con int ())) (mode (Var (Named m))))))
      ((ty (Con int ())) (mode (Atoms (Global Portable))))
      (Exclave (Stack (Tuple ((Var x ()) (Var y ()))))))
     (Let g ()
      ((h
        ((ty
          (Arrow (Moded (Con int ()) (Atoms (Local)))
           (Moded (Con int ()) (Var (Named m))))))))
      () (Nontail (App (Var h ()) (Lit (Int 1)))))
     (Let annotated () () ()
      (Var f
       ((ty
         (Arrow (Moded (Con int ()) (Atoms (Local)))
          (Arrow (Con int ()) (Tuple ((Con int ()) (Con int ())))))))))
     (Let var () () () (Var g ((mode (Atoms (Local))))))
     (Let app () () ()
      (Annotated (App (Var g ()) (Lit (Int 1)))
       ((ty (Con int ())) (mode (Atoms (Local))))))
     (Let_mut counter ((ty (Con int ())) (mode (Atoms (Static)))) (Lit (Int 0)))
     (Let h ()
      ((x
        ((ty
          (Constrained (Con int ())
           ((Submode (lower (Mode (Var (Named m))))
             (upper (Mode (Atoms (Portable))))))))
         (mode (Var (Named m))))))
      ((ty
        (Constrained (Con int ())
         ((Submode (lower (Mode (Var (Named m)))) (upper (Mode (Var (Named n)))))
          (Submode (lower (Mode (Var (Named n))))
           (upper (Mode (Atoms (Nonportable))))))))
       (mode (Var (Named n))))
      (Var x ())))
    type r = {x : int @@ global; y : int}
    type t = A of int @@ global * int

    let f (x @ local) (y : int @ 'm) : int @ global portable =
      exclave_ stack_ (x, y)

    let g (h : int @ local -> int @ 'm) = h 1 [@nontail]
    let annotated = (f : int @ local -> int -> int * int)
    let var = (g @ local)
    let app = (g 1 : int @ local)
    let mut counter : int @ static = 0

    let h
        (x : int @ 'm with 'm <= portable) : int @ 'n
          with 'm <= 'n and 'n <= nonportable =
      x
    |}]
;;

let%expect_test "unnamed mode variables round trip through values" =
  let decls =
    eval_values
      {|
let decls = .< struct
  let f (g : int -> int @ _) = g
  let h (g : int @ local _ -> int @ global _) = g
end >.
|}
      "Gen.decls"
  in
  (match Syntax_value.Program.of_value decls ~loc:Loc.none with
   | Ok program -> print_string (Printer.program program)
   | Error error -> print_error error);
  [%expect
    {|
    let f (g : int -> int @ _) = g
    let h (g : int @ local _ -> int @ global _) = g
    |}]
;;

let%expect_test "nontail is rejected in Stag.Expr.Attributed" =
  let at txt = Located.create ~loc:Loc.none txt in
  let app =
    at
      (Syntax.Expr.App
         ( at (Syntax.Expr.Var (Path (Syntax.Path.name "f"), Syntax.Annot.none))
         , at (Syntax.Expr.Lit (Int 1L)) ))
  in
  let check_attr name payload =
    let expr =
      at
        (Syntax.Expr.Attributed
           (app, { name = at name; payload = Option.map payload ~f:at }))
    in
    match
      Syntax_value.Expr.of_value (Syntax_value.Expr.to_value expr) ~loc:Loc.none
    with
    | Ok expr -> print_endline (Printer.expr expr)
    | Error error -> print_error error
  in
  check_attr "nontail" None;
  check_attr "nontail" (Some "x");
  check_attr "warning" (Some "-unused-arm");
  [%expect
    {|
    Malformed syntax: expected an attribute other than `nontail` (use Stag.Expr.Nontail), got {`name = "nontail"; `payload = None}, within Stag.Expr.Attributed argument 1
    Malformed syntax: expected an attribute other than `nontail` (use Stag.Expr.Nontail), got {`name = "nontail"; `payload = Some "x"}, within Stag.Expr.Attributed argument 1
    f 1 [@warning "-unused-arm"]
    |}]
;;

let%expect_test "modular implicit AST constructs round trip through values" =
  let decls =
    eval_values
      {|
let int_ty = Stag.Type_expr.con "int" []
let copy_sig = Stag.Module_type.Path "Copy"
let copy_int =
  Stag.Module_type.With
    (Ptr.make
       (copy_sig,
        Stag.Module_type.Constraint.With_type
          ([], {`name = "t"; `params = []; `kind = Stag.Type_decl.Kind.Alias int_ty})))
let decls = [
  Stag.Toplevel.Implicit_module {
    `name = "My_int";
    `type_params = [];
    `implicit_params = [];
    `mty = Some copy_int;
    `rhs = Stag.Implicit_module_rhs.Implicit_struct [
      Stag.Toplevel.Type_nonrec {`name = "t"; `params = []; `kind = Stag.Type_decl.Kind.Alias int_ty};
      Stag.Toplevel.let_ "free" ["_"] (Stag.Expr.Lit Stag.Lit.Unit);
      Stag.Toplevel.let_ "copy" ["x"] (Stag.Expr.var "x");
    ];
  };
  Stag.Toplevel.Implicit_module {
    `name = "My_alias";
    `type_params = [];
    `implicit_params = [("E", copy_sig)];
    `mty = None;
    `rhs = Stag.Implicit_module_rhs.Implicit_alias (Stag.Path.Name "My_int");
  };
  Stag.Toplevel.Let
    ("use_imp",
     [("C", copy_sig)],
     [("x", Stag.Annot.ty (Stag.Type_expr.con "C.t" []))],
     Stag.Annot.none,
     Stag.Expr.Let_module
       (Ptr.make {
         `name = "Local_c";
         `mty = Some copy_int;
         `mod_expr = Stag.Module_expr.Path (Stag.Path.Name "My_int");
         `body =
           Stag.Expr.Implicit_app
             (Ptr.make (Stag.Expr.var "copy", Stag.Path.Name "Local_c"));
         `implicit_ = true;
       }));
  Stag.Toplevel.Let_nonrec
    ("fn_ty",
     [],
     [("g", Stag.Annot.ty
              (Stag.Type_expr.Implicit_arrow
                 (Ptr.make ("C", copy_sig, Stag.Type_expr.con "C.t" []))))],
     Stag.Annot.none,
     Stag.Expr.Fun (Ptr.make ([("C", copy_sig)], [], Stag.Expr.var "g")));
  Stag.Toplevel.Let
    ("row_imp",
     [],
     [("r", Stag.Annot.ty
              (Stag.Type_expr.Constrained
                 (Ptr.make
                    (Stag.Type_expr.Record (Stag.Type_expr.Row.Var "r"),
                     [Stag.Mode_expr.Constraint.Row_implicit ("r", "Copy")]))))],
     Stag.Annot.none,
     Stag.Expr.var "r");
]
|}
      "Gen.decls"
  in
  (match Syntax_value.Program.of_value decls ~loc:Loc.none with
   | Ok program ->
     print_string (Printer.program program);
     Round_trip.program program
   | Error error -> print_error error);
  [%expect
    {|
    implicit module My_int : Copy with type t = int = struct
      type nonrec t = int

      let free _ = ()
      let copy x = x
    end

    implicit module My_alias {E : Copy} = My_int

    let use_imp {C : Copy} (x : C.t) =
      let implicit module Local_c : Copy with type t = int = My_int in
      copy {Local_c}

    let nonrec fn_ty (g : {C : Copy} -> C.t) = fun {C : Copy} -> g
    let row_imp (r : {..'r} with ..'r : Copy) = r
    |}]
;;

let%expect_test "modular implicit AST validation errors" =
  let values =
    eval_values
      {|
let bad_im_name = [
  Stag.Toplevel.Implicit_module {
    `name = "lower";
    `type_params = [];
    `implicit_params = [];
    `mty = None;
    `rhs = Stag.Implicit_module_rhs.Implicit_alias (Stag.Path.Name "M");
  };
]
let bad_im_apply = [
  Stag.Toplevel.Implicit_module {
    `name = "Bad";
    `type_params = [];
    `implicit_params = [];
    `mty = None;
    `rhs = Stag.Implicit_module_rhs.Implicit_apply {`functor_ = Stag.Path.Name "F"; `args = []};
  };
]
let bad_im_struct_no_mty = [
  Stag.Toplevel.Implicit_module {
    `name = "Bad_struct";
    `type_params = [];
    `implicit_params = [];
    `mty = None;
    `rhs = Stag.Implicit_module_rhs.Implicit_struct [];
  };
]
let bad_fun_empty = Stag.Expr.Fun (Ptr.make ([], [], Stag.Expr.int 1))
let bad_with_type = [
  Stag.Toplevel.Implicit_module {
    `name = "Bad_with";
    `type_params = [];
    `implicit_params = [];
    `mty = Some (Stag.Module_type.With
                   (Ptr.make
                      (Stag.Module_type.Path "S",
                       Stag.Module_type.Constraint.With_type
                         ([], {`name = "t"; `params = []; `kind = Stag.Type_decl.Kind.Abstract}))));
    `rhs = Stag.Implicit_module_rhs.Implicit_alias (Stag.Path.Name "M");
  };
]
|}
  in
  print_program (values "Gen.bad_im_name");
  print_program (values "Gen.bad_im_apply");
  print_program (values "Gen.bad_im_struct_no_mty");
  print_expr (values "Gen.bad_fun_empty");
  print_program (values "Gen.bad_with_type");
  [%expect
    {|
    Malformed syntax: expected a capitalized identifier, got "lower", within element 0 > Stag.Toplevel.Implicit_module > field `name
    Malformed syntax: expected at least one functor argument in Implicit_apply, got Stag.Implicit_module_rhs.Implicit_apply {`args = Nil; `functor_ = Stag.Path.Name "F"}, within element 0 > Stag.Toplevel.Implicit_module > field `rhs > Stag.Implicit_module_rhs.Implicit_apply
    Malformed syntax: expected a signature annotation for Implicit_struct, got {`implicit_params = Nil; `mty = None; `name = "Bad_struct"; `rhs = Stag.Implicit_module_rhs.Implicit_struct Nil; `type_params = Nil}, within element 0 > Stag.Toplevel.Implicit_module
    Malformed syntax: expected at least one parameter, got Stag.Expr.Fun (Ptr.make (Nil, Nil, Stag.Expr.Lit (Stag.Lit.Int 1)))
    Malformed syntax: expected a type alias declaration in With_type, got Stag.Module_type.Constraint.With_type (Nil, {`kind = Stag.Type_decl.Kind.Abstract; `name = "t"; `params = Nil}), within element 0 > Stag.Toplevel.Implicit_module > field `mty > Stag.Module_type.With argument 1
    |}]
;;

let%expect_test "inline mode bounds and projected joins round trip through \
                 values"
  =
  let decls =
    eval_values
      {|
let decls = .< struct
  let f (x : 'a @ 'm[<= global, >= portable]) : 'b @ _[>= gc, >= stage('m)] = x
  let g (x : 'a @ 'f) (y : 'b @ 'xs) : 'c @ 'out[>= gc, >= stage('f, 'xs)] = x
  let h (x : 'a @ 'f -> 'b @ 'xs -> 'c @ 'out with stage('f, 'xs) <= stage('out) and release(locality('f, 'xs)) <= locality('out)) = x
end >.
|}
      "Gen.decls"
  in
  (match Syntax_value.Program.of_value decls ~loc:Loc.none with
   | Ok program -> print_string (Printer.program program)
   | Error error -> print_error error);
  [%expect
    {|
    let f (x : 'a @ 'm[<= global, >= portable]) : 'b @ _[>= gc, >= stage('m)] = x
    let g (x : 'a @ 'f) (y : 'b @ 'xs) : 'c @ 'out[>= gc, >= stage('f, 'xs)] = x

    let h
        (x : 'a @ 'f -> 'b @ 'xs -> 'c @ 'out
           with stage('f, 'xs) <= stage('out)
           and release(locality('f, 'xs)) <= locality('out)) =
      x
    |}]
;;

let%expect_test "inline mode bounds and projected joins validation errors" =
  let values =
    eval_values
      {|
let mk_val mode = [
  Stag.Toplevel.Let
    ("f", [], [], {`ty = Some (Stag.Type_expr.Arrow (Ptr.make (
       Stag.Type_expr.Moded (Ptr.make (Stag.Type_expr.Con (Stag.Path.Name "int", []), mode)),
       Stag.Type_expr.Con (Stag.Path.Name "int", [])))); `mode = None},
     Stag.Expr.Fun (Ptr.make ([], [("x", {`ty = None; `mode = None})], Stag.Expr.Var (Stag.Path.Name "x", {`ty = None; `mode = None}))))
]
let empty_bounds = mk_val (Stag.Mode_expr.Var_bounded (Stag.Mode_expr.Var_name.Named "m", []))
let anon_var_target = mk_val (Stag.Mode_expr.Var_bounded (Stag.Mode_expr.Var_name.Named "m", [Stag.Mode_expr.Var_bound.At_most (Stag.Mode_expr.Var_bound.Target.Var Stag.Mode_expr.Var_name.Anonymous)]))
let empty_axis_vars = mk_val (Stag.Mode_expr.Var_bounded (Stag.Mode_expr.Var_name.Named "m", [Stag.Mode_expr.Var_bound.At_least (Stag.Mode_expr.Var_bound.Target.Axis (Stag.Mode_expr.Axis.Stage, []))]))
let anon_axis_target = mk_val (Stag.Mode_expr.Var_bounded (Stag.Mode_expr.Var_name.Named "m", [Stag.Mode_expr.Var_bound.At_least (Stag.Mode_expr.Var_bound.Target.Axis (Stag.Mode_expr.Axis.Stage, [Stag.Mode_expr.Var_name.Anonymous]))]))
let at_most_multi_axis = mk_val (Stag.Mode_expr.Var_bounded (Stag.Mode_expr.Var_name.Named "m", [Stag.Mode_expr.Var_bound.At_most (Stag.Mode_expr.Var_bound.Target.Axis (Stag.Mode_expr.Axis.Stage, [Stag.Mode_expr.Var_name.Named "a"; Stag.Mode_expr.Var_name.Named "b"]))]))
let short_axis_join = [
  Stag.Toplevel.Let
    ("f", [], [], {`ty = Some (Stag.Type_expr.Constrained (Ptr.make (
       Stag.Type_expr.Con (Stag.Path.Name "int", []),
       [Stag.Mode_expr.Constraint.Submode (Ptr.make (
          Stag.Mode_expr.Term.Axis_join (Stag.Mode_expr.Axis.Stage, [Stag.Mode_expr.Var (Stag.Mode_expr.Var_name.Named "m")]),
          Stag.Mode_expr.Term.Axis (Stag.Mode_expr.Axis.Stage, Stag.Mode_expr.Var (Stag.Mode_expr.Var_name.Named "n"))))]))); `mode = None},
     Stag.Expr.int 1)
]
|}
  in
  print_program (values "Gen.empty_bounds");
  print_program (values "Gen.anon_var_target");
  print_program (values "Gen.empty_axis_vars");
  print_program (values "Gen.anon_axis_target");
  print_program (values "Gen.at_most_multi_axis");
  print_program (values "Gen.short_axis_join");
  [%expect
    {|
    Malformed syntax: expected at least one inline mode bound, got Stag.Mode_expr.Var_bounded (Stag.Mode_expr.Var_name.Named "m", Nil), within element 0 > Stag.Toplevel.Let argument 3 > field `ty > Stag.Type_expr.Arrow argument 0 > Stag.Type_expr.Moded argument 1
    Malformed syntax: expected a named mode variable, got Stag.Mode_expr.Var_name.Anonymous, within element 0 > Stag.Toplevel.Let argument 3 > field `ty > Stag.Type_expr.Arrow argument 0 > Stag.Type_expr.Moded argument 1 > Stag.Mode_expr.Var_bounded argument 1 > element 0 > Stag.Mode_expr.Var_bound.At_most > Stag.Mode_expr.Var_bound.Target.Var
    Malformed syntax: expected at least one named mode variable, got Stag.Mode_expr.Var_bound.Target.Axis (Stag.Mode_expr.Axis.Stage, Nil), within element 0 > Stag.Toplevel.Let argument 3 > field `ty > Stag.Type_expr.Arrow argument 0 > Stag.Type_expr.Moded argument 1 > Stag.Mode_expr.Var_bounded argument 1 > element 0 > Stag.Mode_expr.Var_bound.At_least
    Malformed syntax: expected a named mode variable, got Stag.Mode_expr.Var_name.Anonymous, within element 0 > Stag.Toplevel.Let argument 3 > field `ty > Stag.Type_expr.Arrow argument 0 > Stag.Type_expr.Moded argument 1 > Stag.Mode_expr.Var_bounded argument 1 > element 0 > Stag.Mode_expr.Var_bound.At_least > Stag.Mode_expr.Var_bound.Target.Axis argument 1 > element 0
    Malformed syntax: expected a single variable for <= axis bound, got Stag.Mode_expr.Var_bound.At_most (Stag.Mode_expr.Var_bound.Target.Axis (Stag.Mode_expr.Axis.Stage, Cons (Box.make (Stag.Mode_expr.Var_name.Named "a", Cons (Box.make (Stag.Mode_expr.Var_name.Named "b", Nil)))))), within element 0 > Stag.Toplevel.Let argument 3 > field `ty > Stag.Type_expr.Arrow argument 0 > Stag.Type_expr.Moded argument 1 > Stag.Mode_expr.Var_bounded argument 1 > element 0
    Malformed syntax: expected at least two mode variables in Axis_join, got Stag.Mode_expr.Term.Axis_join (Stag.Mode_expr.Axis.Stage, Cons (Box.make (Stag.Mode_expr.Var (Stag.Mode_expr.Var_name.Named "m"), Nil))), within element 0 > Stag.Toplevel.Let argument 3 > field `ty > Stag.Type_expr.Constrained argument 1 > element 0 > Stag.Mode_expr.Constraint.Submode argument 0
    |}]
;;

let%expect_test "coroutine syntax round-trips through Stag values" =
  let source =
    {|
type c1['k] = (int @ local =[string @ global]=> bool @ local read_only)[Read_k]
type c2 = (int =[string]=> bool)[_]
type c3 = int =[string]=> bool
type u1['k] = (int @ local => string @ local)['k]
type u2 = (int => string)[_]
type u3 = int => string
type yield = int
let g1 = fun x => yield x
let g2 = fun () : int => yield_from (&c) 1
let g3 = fun (a, b) =>> Int.add a b
|}
  in
  let program = parse source in
  let value = Syntax_value.Program.to_value program in
  let decoded =
    match Syntax_value.Program.of_value value ~loc:Loc.none with
    | Ok decoded -> decoded
    | Error err -> failwith (Error.to_string_hum err)
  in
  print_s [%message "equal" ~_:(Syntax.Program.equal program decoded : bool)];
  print_endline (Printer.program decoded);
  [%expect
    {|
    (equal true)
    type c1['k] = (int @ local =[string @ global]=> bool @ local read_only)[Read_k]
    type c2 = (int =[string]=> bool)[_]
    type c3 = int =[string]=> bool
    type u1['k] = (int @ local => string @ local)['k]
    type u2 = (int => string)[_]
    type u3 = int => string
    type yield = int

    let g1 = fun x => yield x
    let g2 = fun () : int => yield_from &c 1
    let g3 = fun (a, b) =>> Int.add a b
    |}]
;;
