(* Tuple types are laid out as the operands of [*], a symmetric operator
   (expressions_operators.ml): packed, and on several lines, each [*]
   starting its line, the first element indented by 2 from it; an element on
   several lines after a [*] alone on its line, except an element which
   starts with a bracket, after [* ]. The labelled elements are
   complex (fields_in_lists.ml). The arguments of a constructor, separated by
   [*], are laid out as a tuple type. *)

(* 1. Packed. *)
type t1 = aaaaaaaaaaaaaaaa * bbbbbbbbbbbbbbbbbbbbb
type t1_long =
    aaaaaaaaaaaaaaaa * bbbbbbbbbbbbbbbbbbbbb
  * cccccccccccccccccccccc * ddddddddddddddddddd * eeee

(* 2. An element on several lines, which starts with a bracket. *)
type t2 =
    aaaaaaaaaaaaaaaa
  * ( bbbbbbbbbbbbbbbbbbbbb -> cccccccccccccccccccccc -> ddddddddddddddddddd
      -> eeeeeeeeeeeeeeee
    )
  * f

(* 2b. An element on several lines which starts with a bracket: after [*]
   on its line, the bracket in the column it would have on the next line. *)
type t2_bracket =
  | Row_tag of
        name_tag
      * ( [`OF] tok * [`AMPERSAND] tok option
        * (core_type, [`AMPERSAND]) separated_list
        ) option
      * attribute list
      * docstring option

(* 3. Labelled elements. *)
type t3 =
    aaaaaaaaaaa:int
  * bbbbbbbbbbbbbbb:string
  * cccccccccccc
  * dddddddddddddd:float list

(* 4. In a bracket: the first element where the content of the bracket
   starts, the next lines starting with [*] in the column of the bracket. *)
type t4 =
  ( aaaaaaaaaaaaaaaa * bbbbbbbbbbbbbbbbbbbbb
  * cccccccccccccccccccccc * ddddddddddddddd
  ) list

(* 5. After a token: [:], [of], in a field, before [->]. *)
val v5 :
    aaaaaaaaaaaaaaaa * bbbbbbbbbbbbbbbbbbbbb
  * cccccccccccccccccccccc * dddddddddddddddddd

type t5_field =
  { field :
        aaaaaaaaaaaaaaaa * bbbbbbbbbbbbbbbbbbbbb
      * cccccccccccccccccccccc * ddddddddd
  }

type t5_arrow =
    aaaaaaaaaaaaaaaa * bbbbbbbbbbbbbbbbbbbbb
  * cccccccccccccccccccccc * ddddddddddd
  -> eeeeee

(* 6. Arguments of constructors. *)
type t6 =
    Constructor of
        aaaaaaaaaaaaaaaa * bbbbbbbbbbbbbbbbbbbbb
      * cccccccccccccccccccccc * dddddddddddd

type t6_gadt =
    Gadt :
        aaaaaaaaaaaaaaaa * bbbbbbbbbbbbbbbbbbbbb
      * cccccccccccccccccccccc * ddddddddddddddd
  -> t6_gadt
