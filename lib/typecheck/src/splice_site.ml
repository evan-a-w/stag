open! Import

module Key = struct
  module T = struct
    type t =
      { quote : int
      ; locals : String.Set.t
      }
    [@@deriving compare, sexp_of]
  end

  include T
  include Comparable.Make_plain (T)
end

type t =
  { site : Type.splice_site
  ; captured : Typed.Toplevel_ident.t String.Table.t
  }
