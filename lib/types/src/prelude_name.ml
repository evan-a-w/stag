open! Import

let cons = Canonical_name.prelude [] "Cons"
let division_by_zero = Canonical_name.prelude [] "Division_by_zero"
let nil = Canonical_name.prelude [] "Nil"
let none = Canonical_name.prelude [] "None"
let some = Canonical_name.prelude [] "Some"
let box = Canonical_name.prelude [] "box"
let list = Canonical_name.prelude [] "list"
let offset = Canonical_name.prelude [] "offset"
let option = Canonical_name.prelude [] "option"

module Box = struct
  let make = Canonical_name.prelude [ "Box" ] "make"
end

module Ptr = struct
  let make = Canonical_name.prelude [ "Ptr" ] "make"
end

module Stag = struct
  let append = Canonical_name.prelude [ "Stag" ] "append"

  module Constructor_ref = struct
    let t = Canonical_name.prelude [ "Stag"; "Constructor_ref" ] "t"
  end

  module Expr = struct
    let t = Canonical_name.prelude [ "Stag"; "Expr" ] "t"
  end

  module Field_ref = struct
    let t = Canonical_name.prelude [ "Stag"; "Field_ref" ] "t"
  end

  module Lit = struct
    let t = Canonical_name.prelude [ "Stag"; "Lit" ] "t"
  end

  module Mode_expr = struct
    let t = Canonical_name.prelude [ "Stag"; "Mode_expr" ] "t"

    module Atom = struct
      let t = Canonical_name.prelude [ "Stag"; "Mode_expr"; "Atom" ] "t"
    end

    module Axis = struct
      let t = Canonical_name.prelude [ "Stag"; "Mode_expr"; "Axis" ] "t"
    end

    module Constraint = struct
      let t = Canonical_name.prelude [ "Stag"; "Mode_expr"; "Constraint" ] "t"
    end

    module Layout_var = struct
      let t = Canonical_name.prelude [ "Stag"; "Mode_expr"; "Layout_var" ] "t"
    end

    module Term = struct
      let t = Canonical_name.prelude [ "Stag"; "Mode_expr"; "Term" ] "t"
    end

    module Var_name = struct
      let t = Canonical_name.prelude [ "Stag"; "Mode_expr"; "Var_name" ] "t"
    end
  end

  module Offset_step = struct
    let t = Canonical_name.prelude [ "Stag"; "Offset_step" ] "t"
  end

  module Path = struct
    let t = Canonical_name.prelude [ "Stag"; "Path" ] "t"
  end

  module Pattern = struct
    let t = Canonical_name.prelude [ "Stag"; "Pattern" ] "t"

    module Rest = struct
      let t = Canonical_name.prelude [ "Stag"; "Pattern"; "Rest" ] "t"
    end
  end

  module Sealed_expr = struct
    let t = Canonical_name.prelude [ "Stag"; "Sealed_expr" ] "t"
  end

  module Toplevel = struct
    let t = Canonical_name.prelude [ "Stag"; "Toplevel" ] "t"
  end

  module Type = struct
    let t = Canonical_name.prelude [ "Stag"; "Type" ] "t"

    module Decl = struct
      let t = Canonical_name.prelude [ "Stag"; "Type"; "Decl" ] "t"
    end

    module Kind = struct
      let alias = Canonical_name.prelude [ "Stag"; "Type"; "Kind" ] "Alias"
      let record = Canonical_name.prelude [ "Stag"; "Type"; "Kind" ] "Record"
      let variant = Canonical_name.prelude [ "Stag"; "Type"; "Kind" ] "Variant"
    end
  end

  module Type_decl = struct
    module Kind = struct
      let t = Canonical_name.prelude [ "Stag"; "Type_decl"; "Kind" ] "t"
    end

    module Param = struct
      let t = Canonical_name.prelude [ "Stag"; "Type_decl"; "Param" ] "t"
    end
  end

  module Type_expr = struct
    let t = Canonical_name.prelude [ "Stag"; "Type_expr" ] "t"

    module Arg = struct
      let t = Canonical_name.prelude [ "Stag"; "Type_expr"; "Arg" ] "t"
    end

    module Row = struct
      let t = Canonical_name.prelude [ "Stag"; "Type_expr"; "Row" ] "t"
    end
  end

  module Type_ref = struct
    let t = Canonical_name.prelude [ "Stag"; "Type_ref" ] "t"

    module Path = struct
      let prelude =
        Canonical_name.prelude [ "Stag"; "Type_ref"; "Path" ] "Prelude"
      ;;

      let program =
        Canonical_name.prelude [ "Stag"; "Type_ref"; "Path" ] "Program"
      ;;

      let t = Canonical_name.prelude [ "Stag"; "Type_ref"; "Path" ] "t"
    end
  end

  module Value_ref = struct
    let t = Canonical_name.prelude [ "Stag"; "Value_ref" ] "t"
  end
end

module Unsafe = struct
  module Raw_ptr = struct
    let t = Canonical_name.prelude [ "Unsafe"; "Raw_ptr" ] "t"
  end
end
