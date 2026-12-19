open! Import

module Array_buf = struct
  (* Treewalk stores even a zero-byte element as a Value.t. Materialise large
     repeated arrays a page at a time, so their logical size isn't constrained
     by the size of an OCaml array. *)
  module Storage = struct
    type 'a t =
      | Dense of 'a array
      | Zero of
          { capacity : int
          ; header : 'a array
          }
      | Paged of
          { capacity : int
          ; default : 'a
          ; pages : 'a array Int.Table.t
          }

    let page_size = 1024

    let capacity = function
      | Dense data -> Array.length data
      | Zero { capacity; _ } -> capacity
      | Paged { capacity; _ } -> capacity
    ;;

    let make n default =
      if n <= page_size
      then Dense (Array.create ~len:n default)
      else Paged { capacity = n; default; pages = Int.Table.create () }
    ;;

    let address data i =
      match data with
      | Dense data -> data, i
      | Zero { header; _ } -> header, 0
      | Paged { default; pages; _ } ->
        let page =
          Hashtbl.find_or_add pages (i / page_size) ~default:(fun () ->
            Array.create ~len:page_size default)
        in
        page, i % page_size
    ;;

    let read data i =
      match data with
      | Dense data -> data.(i)
      | Zero { header; _ } -> header.(0)
      | Paged { default; pages; _ } ->
        (match Hashtbl.find pages (i / page_size) with
         | None -> default
         | Some page -> page.(i % page_size))
    ;;

    (* Copy the backing arrays, not just the table: a pointer taken before
       growth still refers to the old page. *)
    let copy_prefix data ~capacity ~len ~dummy =
      match data with
      | Zero { header; _ } ->
        Zero
          { capacity; header = [| (if len = 0 then dummy else header.(0)) |] }
      | _ when capacity <= page_size ->
        let dst = Array.create ~len:capacity dummy in
        for i = 0 to len - 1 do
          dst.(i) <- read data i
        done;
        Dense dst
      | Dense data ->
        let dst = make capacity dummy in
        for i = 0 to len - 1 do
          let page, index = address dst i in
          page.(index) <- data.(i)
        done;
        dst
      | Paged { default; pages; _ } ->
        let pages =
          Hashtbl.filter_mapi pages ~f:(fun ~key ~data ->
            let live = len - (key * page_size) in
            if live <= 0
            then None
            else if live >= page_size
            then Some (Array.copy data)
            else (
              let page = Array.create ~len:page_size dummy in
              Array.blit ~src:data ~src_pos:0 ~dst:page ~dst_pos:0 ~len:live;
              Some page))
        in
        let default =
          if Hashtbl.length pages * page_size >= len then dummy else default
        in
        Paged { capacity; default; pages }
    ;;

    let grow data ~capacity:new_capacity ~dummy =
      match data with
      | Zero { header; _ } ->
        (* Every zero-stride address is the array header, which never moves. *)
        Zero { capacity = new_capacity; header }
      | _ -> copy_prefix data ~capacity:new_capacity ~len:(capacity data) ~dummy
    ;;
  end

  type 'a t =
    { mutable data : 'a Storage.t
    ; mutable length : int
    ; limit : int
    }

  let allocate ~layout ~length ~default ~nonzero =
    let limit, is_zero =
      match layout with
      | Some layout ->
        Runtime_block.max_array_capacity layout, Layout.bytes layout = 0
      | None -> Array_capacity.max_length, false
    in
    if Int64.(length < 0L || length > of_int limit)
    then None
    else (
      let length = Int64.to_int_trunc length in
      let data =
        if is_zero
        then Storage.Zero { capacity = length; header = [| default |] }
        else nonzero length
      in
      Some { data; length; limit })
  ;;

  let create ?layout ~dummy items =
    let default =
      match items with
      | [] -> dummy
      | h :: _ -> h
    in
    allocate
      ~layout
      ~length:(Int64.of_int (List.length items))
      ~default
      ~nonzero:(fun _ -> Storage.Dense (Array.of_list items))
  ;;

  let make ?layout length x =
    allocate ~layout ~length ~default:x ~nonzero:(fun n -> Storage.make n x)
  ;;

  let copy t ~dummy =
    let data =
      Storage.copy_prefix t.data ~capacity:t.length ~len:t.length ~dummy
    in
    { t with data }
  ;;

  let length t = t.length
  let capacity t = Storage.capacity t.data

  let backing_array t =
    match t.data with
    | Storage.Dense data -> Some data
    | Zero _ | Paged _ -> None
  ;;

  let address t i = Storage.address t.data i
  let get_unchecked t i = Storage.read t.data i

  let write t i v =
    let data, index = address t i in
    data.(index) <- v
  ;;

  let check_index t i =
    if Int64.(i < 0L || i >= of_int t.length)
    then None
    else Some (Int64.to_int_trunc i)
  ;;

  let get t i =
    match check_index t i with
    | None -> None
    | Some i -> Some (get_unchecked t i)
  ;;

  let set t i v =
    match check_index t i with
    | None -> false
    | Some i ->
      write t i v;
      true
  ;;

  let push t v ~dummy =
    let cap = Storage.capacity t.data in
    let%map.Option () =
      if t.length < cap
      then Some ()
      else (
        let%map.Option capacity = Array_capacity.grow ~limit:t.limit cap in
        t.data <- Storage.grow t.data ~capacity ~dummy)
    in
    write t t.length v;
    t.length <- t.length + 1
  ;;

  let pop t =
    if t.length = 0
    then None
    else (
      t.length <- t.length - 1;
      Some (get_unchecked t t.length))
  ;;

  let clear t = t.length <- 0
end

module Field_path = struct
  module Step = struct
    type t =
      | Field of
          { index : int
          ; name : string
          }
      | Poly_field of string
    [@@deriving sexp_of, equal]
  end

  type t = Step.t list [@@deriving sexp_of, equal]
end

module Exn_tag = struct
  type t =
    | Static of Canonical_name.t
    | Generative of
        { id : int64
        ; name : Canonical_name.t
        }
  [@@deriving equal, sexp_of]
end

type t =
  | Int of int64
  | Bool of bool
  | String of string
  | Char of char
  | Unit
  | Tuple of t list
  | Array of t Array_buf.t
  | Ptr of
      { cell : cell
      ; path : Field_path.t
      }
  | Raw_ptr of int64
  | Offset of Field_path.t
  | Box of t
  | Construct of Typed.Constructor_ref.t * t list
  | Dynamic_exn of
      { id : int64
      ; name : Canonical_name.t
      ; args : t list
      }
  | Record of Typed.Record_type.t * t array
  | Poly_record of t String.Map.t
  | Poly_variant of string * t
  | Function of
      { args : Typed.Ident.t list
      ; body : Typed.Expr.t
      ; env : t Env.t
      ; level : int
      ; type_subst : Type_subst.t
      ; viewpoint : Module_path.t option
      }
  | Code of code
  | Prim of
      { prim : Prim.t
      ; applied : t list
      }
  | External of
      { symbol : string
      ; kind : External_kind.t
      ; applied : t list
      }
  | Intrinsic of
      { intrinsic : Intrinsic.t
      ; applied : t list
      ; viewpoint : Module_path.t option
      }
  | Type of Syntax.Type_expr.t
  | Ref of Decl_ref.t
  | Sealed_expr of Syntax.Sealed_expr.t
  | Package of package_slot_value array
  | Coroutine of coroutine

and coroutine =
  { plan : Suspension_plan.t
  ; env : t Env.t (** Its captures. *)
  ; level : int
  ; type_subst : Type_subst.t
  ; viewpoint : Module_path.t option
  ; state : coroutine_state
  }

and coroutine_state =
  | Start
  | Suspended of
      { resume : Suspension_plan.Block_id.t
      ; live : (Typed.Ident.t * t Env.Slot.t) list
      }
  | Done
  | Running

and package_slot_value =
  | Val of t
  | Mut of t Env.Slot.t
  | Exn of Exn_tag.t

and code =
  { expr : Typed.Expr.t
  ; persistent : captured Typed.Ident.Map.t
  ; type_subst : Type_subst.t
  ; level : int
  ; viewpoint : Module_path.t
  ; scope : Scope.t
  }

and captured =
  { value : t
  ; entry : Captures.Entry.t
  }

and cell =
  | Slot of t Env.Slot.t
  | Element of
      { data : t array
      ; index : int
      }

let same_cell a b =
  match a, b with
  | Slot a, Slot b -> phys_equal a b
  | Element a, Element b -> phys_equal a.data b.data && a.index = b.index
  | Slot _, Element _ | Element _, Slot _ -> false
;;

let rec same a b ~same_name =
  let same_list = List.equal (same ~same_name) in
  match a, b with
  | Int a, Int b -> Int64.equal a b
  | Bool a, Bool b -> Bool.equal a b
  | String a, String b -> String.equal a b
  | Char a, Char b -> Char.equal a b
  | Unit, Unit -> true
  | Tuple a, Tuple b -> same_list a b
  | Raw_ptr a, Raw_ptr b -> Int64.equal a b
  | Offset a, Offset b -> Field_path.equal a b
  | Box a, Box b -> same a b ~same_name
  | Construct (a, a_args), Construct (b, b_args) ->
    same_name (Canonical_name.path a.name) (Canonical_name.path b.name)
    && same_list a_args b_args
  | Dynamic_exn a, Dynamic_exn b ->
    Int64.equal a.id b.id && same_list a.args b.args
  | Record (a, a_fields), Record (b, b_fields) ->
    same_name (Canonical_name.path a.name) (Canonical_name.path b.name)
    && Array.equal (same ~same_name) a_fields b_fields
  | Poly_record a, Poly_record b -> Map.equal (same ~same_name) a b
  | Poly_variant (a_tag, a), Poly_variant (b_tag, b) ->
    String.equal a_tag b_tag && same a b ~same_name
  | Type a, Type b -> Resolved_names.same_type_expr a b ~same_name
  | Ref a, Ref b -> Resolved_names.same_decl_ref a b ~same_name
  | Sealed_expr a, Sealed_expr b ->
    Resolved_names.same_sealed_expr a b ~same_name
  | Ptr a, Ptr b -> same_cell a.cell b.cell && Field_path.equal a.path b.path
  | Array a, Array b -> phys_equal a b
  | Function a', Function b' ->
    (* An instance of one function: the same function where it is the same
       instance. *)
    phys_equal a b
    || (phys_equal a'.body b'.body
        && phys_equal a'.env b'.env
        && List.equal Typed.Ident.equal a'.args b'.args
        && Type_subst.same a'.type_subst b'.type_subst)
  | ( ( Function _
      | Code _
      | Prim _
      | External _
      | Intrinsic _
      | Package _
      | Coroutine _ )
    , _ ) -> phys_equal a b
  | ( ( Int _
      | Bool _
      | String _
      | Char _
      | Unit
      | Tuple _
      | Raw_ptr _
      | Offset _
      | Box _
      | Construct _
      | Dynamic_exn _
      | Record _
      | Poly_record _
      | Poly_variant _
      | Type _
      | Ref _
      | Sealed_expr _
      | Ptr _
      | Array _ )
    , _ ) -> false
;;

(* A list is [Nil] or [Cons] of an element and a list: constructors without and
   with arguments. *)
let string_list value =
  let rec loop acc : t -> _ = function
    | Construct (_, []) -> This (Prim.Value.String_list (List.rev acc))
    | Construct (_, [ Box (Tuple [ String s; rest ]) ]) -> loop (s :: acc) rest
    | _ -> Null
  in
  loop [] value
;;

let to_prim : t -> Prim.Value.t or_null = function
  | Int n -> This (Int n)
  | Bool b -> This (Bool b)
  | String s -> This (String s)
  | Char c -> This (Char c)
  | Unit -> This Unit
  | Construct _ as value -> string_list value
  | Tuple _
  | Array _
  | Ptr _
  | Raw_ptr _
  | Offset _
  | Box _
  | Dynamic_exn _
  | Record _
  | Poly_record _
  | Poly_variant _
  | Function _
  | Code _
  | Prim _
  | External _
  | Intrinsic _
  | Type _
  | Ref _
  | Sealed_expr _
  | Package _
  | Coroutine _ -> Null
;;

let of_lit : Syntax.Lit.t -> t = function
  | Int n -> Int n
  | Bool b -> Bool b
  | String s -> String s
  | Char c -> Char c
  | Unit -> Unit
;;

let ptr value = Ptr { cell = Slot { value = This value }; path = [] }

let rec project (value : t) (path : Field_path.t) =
  match path with
  | [] -> Ok value
  | Field { index; name = _ } :: path ->
    (match value with
     | Record (_, values) when index < Array.length values ->
       project values.(index) path
     | _ -> Or_error.error_s [%message "Field of a non-record" (index : int)])
  | Poly_field label :: path ->
    (match value with
     | Poly_record fields ->
       (match Map.find fields label with
        | Some field -> project field path
        | None ->
          Or_error.error_s
            [%message "No such polymorphic record field" (label : string)])
     | _ ->
       Or_error.error_s
         [%message "Field of a non-polymorphic-record" (label : string)])
;;

(* Fields are copied on the way, so a record is never mutated in place: other
   holders of the record's value are unchanged. *)
let rec update (value : t) (path : Field_path.t) ~value_to_store =
  match path with
  | [] -> Ok value_to_store
  | Field { index; name = _ } :: path ->
    (match value with
     | Record (record_type, values) when index < Array.length values ->
       let%map.Or_error inner = update values.(index) path ~value_to_store in
       let values = Array.copy values in
       values.(index) <- inner;
       Record (record_type, values)
     | _ -> Or_error.error_s [%message "Field of a non-record" (index : int)])
  | Poly_field label :: path ->
    (match value with
     | Poly_record fields ->
       (match Map.find fields label with
        | None ->
          Or_error.error_s
            [%message "No such polymorphic record field" (label : string)]
        | Some field ->
          let%map.Or_error field = update field path ~value_to_store in
          Poly_record (Map.set fields ~key:label ~data:field))
     | _ ->
       Or_error.error_s
         [%message "Field of a non-polymorphic-record" (label : string)])
;;

let cell_contents = function
  | Slot { value = This value } -> Ok value
  | Slot { value = Null } ->
    Or_error.error_s [%message "A pointer to a variable not yet set"]
  | Element { data; index } -> Ok data.(index)
;;

let load ~cell ~path =
  Or_error.bind (cell_contents cell) ~f:(fun value -> project value path)
;;

let store ~cell ~path ~value =
  let%map.Or_error content =
    Or_error.bind (cell_contents cell) ~f:(fun old ->
      update old path ~value_to_store:value)
  in
  match cell with
  | Slot slot -> slot.value <- This content
  | Element { data; index } -> data.(index) <- content
;;

(* Unqualified, as fields are looked up in the record's type. *)
let field_name (record_type : Typed.Record_type.t) index =
  record_type.fields.(index).name
;;

let print_budget = 100_000
let max_print_depth = 1024

let sexp_of_t value =
  let remaining = ref print_budget in
  let rec sexp depth pointers arrays value : Sexp.t =
    if !remaining = 0 || depth >= max_print_depth
    then Atom "<truncated>"
    else (
      decr remaining;
      let sexp_of_t = sexp (depth + 1) pointers arrays in
      match value with
      | Int n -> Atom (Int64.to_string n)
      | Bool b -> sexp_of_bool b
      | String s -> List [ Atom "String"; Atom s ]
      | Char c -> List [ Atom "Char"; sexp_of_char c ]
      | Unit -> Atom "()"
      | Tuple values -> List (Atom "Tuple" :: List.map values ~f:sexp_of_t)
      | Array buf ->
        if List.exists arrays ~f:(phys_equal buf)
        then Atom "<cycle>"
        else
          List
            (Atom "Array"
             :: List.init
                  (Int.min (Array_buf.length buf) (!remaining + 1))
                  ~f:(fun i ->
                    sexp
                      (depth + 1)
                      pointers
                      (buf :: arrays)
                      (Array_buf.get_unchecked buf i)))
      | Ptr { cell; path } ->
        if List.exists pointers ~f:(same_cell cell)
        then Atom "<cycle>"
        else (
          match load ~cell ~path with
          | Ok value ->
            List
              [ Atom "Ptr"; sexp (depth + 1) (cell :: pointers) arrays value ]
          | Error _ -> Atom "<invalid pointer>")
      | Raw_ptr addr -> List [ Atom "Raw_ptr"; Atom (sprintf "0x%Lx" addr) ]
      | Offset _ -> Atom "<offset>"
      | Box value -> List [ Atom "Box"; sexp_of_t value ]
      | Construct ({ name; _ }, [ Box (Tuple [ _; _ ] as cell) ])
        when Option.equal
               Prelude_type.Constructor.equal
               (Prelude_type.Constructor.find name)
               (Some Cons) ->
        (match sexp_of_t cell with
         | List (Atom "Tuple" :: values) -> List (Atom "Cons" :: values)
         | payload -> List [ Atom "Cons"; List [ Atom "Box"; payload ] ])
      | Construct ({ name; _ }, values) ->
        List
          (Atom (Canonical_name.to_string_hum name)
           :: List.map values ~f:sexp_of_t)
      | Dynamic_exn { id = _; name; args = [] } ->
        Atom (Canonical_name.to_string_hum name)
      | Dynamic_exn { id = _; name; args } ->
        List
          (Atom (Canonical_name.to_string_hum name)
           :: List.map args ~f:sexp_of_t)
      | Record (record_type, values) ->
        List
          (Atom (Canonical_name.to_string_hum record_type.name)
           :: Array.to_list
                (Array.mapi values ~f:(fun index value ->
                   Sexp.List
                     [ Atom (field_name record_type index); sexp_of_t value ]))
          )
      | Poly_record fields ->
        [%sexp (Map.map fields ~f:sexp_of_t : Sexp.t String.Map.t)]
      | Poly_variant (tag, Unit) -> Atom ("`" ^ tag)
      | Poly_variant (tag, arg) -> List [ Atom ("`" ^ tag); sexp_of_t arg ]
      | Function _ | Prim _ | External _ | Intrinsic _ -> Atom "<fun>"
      | Package _ -> Atom "<module>"
      | Coroutine _ -> Atom "<coroutine>"
      | Type ty -> List [ Atom "Type"; Syntax.Type_expr.sexp_of_t ty ]
      | Ref ref_ -> List [ Atom "Ref"; Decl_ref.sexp_of_t ref_ ]
      | Sealed_expr sealed ->
        List [ Atom "Sealed_expr"; Syntax.Sealed_expr.sexp_of_t sealed ]
      | Code
          { expr
          ; persistent
          ; level = _
          ; viewpoint = _
          ; type_subst = _
          ; scope = _
          } ->
        List
          (Atom "Code"
           :: Typed.Expr.sexp_of_t expr
           ::
           (if Map.is_empty persistent
            then []
            else
              [ [%sexp
                  (Map.map persistent ~f:(fun { value; entry = _ } ->
                     sexp_of_t value)
                   : Sexp.t Typed.Ident.Map.t)]
              ])))
  in
  sexp 0 [] [] value
;;

exception Too_long
exception Print_limit

let to_string_hum ?max_length value =
  let buffer = Buffer.create 64 in
  let depth = ref 0 in
  let remaining = ref print_budget in
  let pointers = ref [] in
  let arrays = ref [] in
  let add string =
    Buffer.add_string buffer string;
    match max_length with
    | Some max_length when Buffer.length buffer > max_length -> raise Too_long
    | Some _ | None -> ()
  in
  let rec value_ value =
    if !remaining = 0 then raise Print_limit;
    if !depth >= max_print_depth
    then add "<truncated>"
    else (
      incr depth;
      decr remaining;
      print_value value;
      decr depth)
  and print_value : t -> unit = function
    | Int n -> add (Int64.to_string n)
    | Bool b -> add (Bool.to_string b)
    | String s -> add (sprintf "%S" s)
    | Char c -> add (sprintf "%C" c)
    | Unit -> add "()"
    | Tuple values -> tuple values
    | Array buf ->
      if List.exists !arrays ~f:(phys_equal buf)
      then add "<cycle>"
      else if Array_buf.length buf = 0
      then add "[| |]"
      else (
        let previous = !arrays in
        arrays := buf :: previous;
        add "[| ";
        for i = 0 to Array_buf.length buf - 1 do
          if i > 0 then add "; ";
          value_ (Array_buf.get_unchecked buf i)
        done;
        add " |]";
        arrays := previous)
    | Ptr { cell; path } ->
      if List.exists !pointers ~f:(same_cell cell)
      then add "<cycle>"
      else (
        match load ~cell ~path with
        | Ok contents ->
          let previous = !pointers in
          pointers := cell :: previous;
          add "Ptr.make ";
          argument contents;
          pointers := previous
        | Error _ -> add "<invalid pointer>")
    | Raw_ptr addr -> add (sprintf "<raw_ptr 0x%Lx>" addr)
    | Offset _ -> add "<offset>"
    | Box value ->
      add "Box.make ";
      argument value
    | Construct ({ name; _ }, []) -> add (Canonical_name.to_string_hum name)
    | Construct ({ name; _ }, [ (Tuple _ as value) ]) ->
      add (Canonical_name.to_string_hum name);
      add " (";
      value_ value;
      add ")"
    | Construct ({ name; _ }, [ value ]) ->
      add (Canonical_name.to_string_hum name);
      add " ";
      argument value
    | Construct ({ name; _ }, values) ->
      add (Canonical_name.to_string_hum name);
      add " ";
      tuple values
    | Dynamic_exn { id = _; name; args = [] } ->
      add (Canonical_name.to_string_hum name)
    | Dynamic_exn { id = _; name; args = [ (Tuple _ as value) ] } ->
      add (Canonical_name.to_string_hum name);
      add " (";
      value_ value;
      add ")"
    | Dynamic_exn { id = _; name; args = [ value ] } ->
      add (Canonical_name.to_string_hum name);
      add " ";
      argument value
    | Dynamic_exn { id = _; name; args } ->
      add (Canonical_name.to_string_hum name);
      add " ";
      tuple args
    | Record (record_type, values) ->
      add "{";
      Array.iteri values ~f:(fun index value ->
        if index > 0 then add "; ";
        (* The first qualified, as a constructor is: the rest are found from it. *)
        let name =
          if index = 0
          then Canonical_name.to_string_hum record_type.fields.(index)
          else field_name record_type index
        in
        add (sprintf "%s = " name);
        value_ value);
      add "}"
    | Poly_record fields ->
      add "{";
      List.iteri (Map.to_alist fields) ~f:(fun i (label, value) ->
        if i > 0 then add "; ";
        add (sprintf "`%s = " label);
        value_ value);
      add "}"
    | Poly_variant (tag, Unit) -> add ("`" ^ tag)
    | Poly_variant (tag, value) ->
      add (sprintf "`%s " tag);
      argument value
    | Function _ | Prim _ | External _ | Intrinsic _ -> add "<fun>"
    | Package _ -> add "<module>"
    | Coroutine _ -> add "<coroutine>"
    | Code _ -> add "<code>"
    | Type _ -> add "<type>"
    | Ref ref_ -> add (Decl_ref.to_string_hum ref_)
    | Sealed_expr _ -> add "<sealed>"
  and tuple values =
    add "(";
    List.iteri values ~f:(fun i value ->
      if i > 0 then add ", ";
      value_ value);
    add ")"
  and argument (value : t) =
    match value with
    | Construct (_, []) | Dynamic_exn { args = []; _ } | Poly_variant (_, Unit)
      -> value_ value
    | Ptr { cell; _ } when List.exists !pointers ~f:(same_cell cell) ->
      value_ value
    | Ptr _ | Box _ | Construct _ | Dynamic_exn _ | Poly_variant _ ->
      add "(";
      value_ value;
      add ")"
    | Int n when Int64.(n < 0L) ->
      add "(";
      value_ value;
      add ")"
    | _ -> value_ value
  in
  match value_ value with
  | () -> Buffer.contents buffer
  | exception Print_limit ->
    (match add "<truncated>" with
     | () -> Buffer.contents buffer
     | exception Too_long ->
       Buffer.To_string.sub buffer ~pos:0 ~len:(Option.value_exn max_length)
       ^ "...")
  | exception Too_long ->
    Buffer.To_string.sub buffer ~pos:0 ~len:(Option.value_exn max_length)
    ^ "..."
;;

let to_string_for_message = to_string_hum ~max_length:1000
