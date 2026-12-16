open! Import

let registered = ref []

let name modules short =
  let name = Canonical_name.prelude modules short in
  registered := name :: !registered;
  name
;;

let cons = name [] "Cons"
let coroutine_done = name [] "Coroutine_done"
let coroutine_running = name [] "Coroutine_running"
let division_by_zero = name [] "Division_by_zero"
let never = name [] "never"
let nil = name [] "Nil"
let none = name [] "None"
let return_ = name [] "Return"
let some = name [] "Some"
let step = name [] "step"
let yield = name [] "Yield"
let box = name [] "box"
let call = name [] "call"
let resume = name [] "resume"
let coroutine_instance = name [] "coroutine_instance"
let resume_instance = name [] "resume_instance"
let call_read_only = name [] "call_read_only"
let copy = name [] "Copy"
let free = name [] "Free"
let copy_value = name [] "copy"
let free_value = name [] "free"
let list = name [] "list"
let offset = name [] "offset"
let option = name [] "option"

module Box = struct
  let make = name [ "Box" ] "make"
end

module Ptr = struct
  let make = name [ "Ptr" ] "make"
end

module Stag = struct
  let append = name [ "Stag" ] "append"

  module Constructor_ref = struct
    let t = name [ "Stag"; "Constructor_ref" ] "t"
  end

  module Expr = struct
    let t = name [ "Stag"; "Expr" ] "t"
  end

  module Field_ref = struct
    let t = name [ "Stag"; "Field_ref" ] "t"
  end

  module Implicit_module_rhs = struct
    let t = name [ "Stag"; "Implicit_module_rhs" ] "t"
  end

  module Layout = struct
    let size_of = name [ "Stag"; "Layout" ] "size_of"
  end

  module Lit = struct
    let t = name [ "Stag"; "Lit" ] "t"
  end

  module Macro = struct
    let t = name [ "Stag"; "Macro" ] "t"
  end

  module Module_arg = struct
    let t = name [ "Stag"; "Module_arg" ] "t"
  end

  module Module_expr = struct
    let t = name [ "Stag"; "Module_expr" ] "t"
  end

  module Module_ref = struct
    let t = name [ "Stag"; "Module_ref" ] "t"
  end

  module Module_type = struct
    let t = name [ "Stag"; "Module_type" ] "t"

    module Constraint = struct
      let t = name [ "Stag"; "Module_type"; "Constraint" ] "t"
    end

    module Item = struct
      let t = name [ "Stag"; "Module_type"; "Item" ] "t"
    end
  end

  module Mode_expr = struct
    let t = name [ "Stag"; "Mode_expr" ] "t"

    module Atom = struct
      let t = name [ "Stag"; "Mode_expr"; "Atom" ] "t"
    end

    module Axis = struct
      let t = name [ "Stag"; "Mode_expr"; "Axis" ] "t"
    end

    module Bound = struct
      let t = name [ "Stag"; "Mode_expr"; "Bound" ] "t"
    end

    module Constraint = struct
      let t = name [ "Stag"; "Mode_expr"; "Constraint" ] "t"
    end

    module Layout_var = struct
      let t = name [ "Stag"; "Mode_expr"; "Layout_var" ] "t"
    end

    module Term = struct
      let t = name [ "Stag"; "Mode_expr"; "Term" ] "t"
    end

    module Var_bound = struct
      let t = name [ "Stag"; "Mode_expr"; "Var_bound" ] "t"

      module Target = struct
        let t = name [ "Stag"; "Mode_expr"; "Var_bound"; "Target" ] "t"
      end
    end

    module Var_name = struct
      let t = name [ "Stag"; "Mode_expr"; "Var_name" ] "t"
    end
  end

  module Offset_step = struct
    let t = name [ "Stag"; "Offset_step" ] "t"
  end

  module Path = struct
    let t = name [ "Stag"; "Path" ] "t"
  end

  module Pattern = struct
    let t = name [ "Stag"; "Pattern" ] "t"

    module Rest = struct
      let t = name [ "Stag"; "Pattern"; "Rest" ] "t"
    end
  end

  module Sealed_expr = struct
    let t = name [ "Stag"; "Sealed_expr" ] "t"
  end

  module Sig_item = Module_type.Item

  module Toplevel = struct
    let t = name [ "Stag"; "Toplevel" ] "t"
  end

  module Type = struct
    let t = name [ "Stag"; "Type" ] "t"

    module Decl = struct
      let t = name [ "Stag"; "Type"; "Decl" ] "t"
    end

    module Kind = struct
      let alias = name [ "Stag"; "Type"; "Kind" ] "Alias"
      let record = name [ "Stag"; "Type"; "Kind" ] "Record"
      let variant = name [ "Stag"; "Type"; "Kind" ] "Variant"
    end
  end

  module Type_decl = struct
    module Kind = struct
      let t = name [ "Stag"; "Type_decl"; "Kind" ] "t"
    end

    module Param = struct
      let t = name [ "Stag"; "Type_decl"; "Param" ] "t"
    end
  end

  module Type_expr = struct
    let t = name [ "Stag"; "Type_expr" ] "t"

    module Arg = struct
      let t = name [ "Stag"; "Type_expr"; "Arg" ] "t"
    end

    module Bound = struct
      let t = name [ "Stag"; "Type_expr"; "Bound" ] "t"
    end

    module Bound_lock = struct
      let t = name [ "Stag"; "Type_expr"; "Bound_lock" ] "t"
    end

    module Frame = struct
      let t = name [ "Stag"; "Type_expr"; "Frame" ] "t"
    end

    module Frame_ability = struct
      let t = name [ "Stag"; "Type_expr"; "Frame_ability" ] "t"
    end

    module Row = struct
      let t = name [ "Stag"; "Type_expr"; "Row" ] "t"
    end
  end

  module Type_ref = struct
    let t = name [ "Stag"; "Type_ref" ] "t"

    module Path = struct
      let prelude = name [ "Stag"; "Type_ref"; "Path" ] "Prelude"
      let program = name [ "Stag"; "Type_ref"; "Path" ] "Program"
      let t = name [ "Stag"; "Type_ref"; "Path" ] "t"
    end
  end

  module Value_ref = struct
    let t = name [ "Stag"; "Value_ref" ] "t"
  end
end

module Unsafe = struct
  module Raw_ptr = struct
    let t = name [ "Unsafe"; "Raw_ptr" ] "t"
  end
end

let all = List.rev !registered
