(* The lists in brackets, on several lines: their elements start in the same
   column on every line. A bracket glued after something ([matrix.%{],
   [M.(]) has its content on the next lines. *)

let index_user =
  matrix.%{
    aaaaaaaaaaaaaaaa; bbbbbbbbbbbbbbbbbbbbb; cccccccccccccccccccc; dddddddddd
  }

let index_paren =
  matrix.%(
    aaaaaaaaaaaaaaaa; bbbbbbbbbbbbbbbbbbbbb; cccccccccccccccccccc; dddddddddd
  )

let index_builtin =
  array.(
    aaaaaaaaaaaaaaaa + bbbbbbbbbbbbbbbbbbbbb + cccccccccccccccccccc + dddddddddd
  )

let index_string =
  string.[
    aaaaaaaaaaaaaaaa + bbbbbbbbbbbbbbbbbbbbb + cccccccccccccccccccc + dddddddddd
  ]

let index_qualified =
  matrix.M.%{aaaaaaaaaaaaaaaa; bbbbbbbbbbbbbbbbbbbbb; cccccccccccccccccccc; ddd}

let index_assign =
  matrix.%{aaaaaaaaaaaaaaaa; bbbbbbbbbbbbbbbbbbbbb; cccccccccccccccccccc} <-
    value

let open_paren =
  M.(
    aaaaaaaaaaaaaaaa, bbbbbbbbbbbbbbbbbbbbb, cccccccccccccccccccc, dddddddddddd
  )

let open_record =
  M.{
    aaaaaaaaaaaaaaaa = 1; bbbbbbbbbbbbbbbbbbbbb = 2; cccccccccccccccccccccc = 3
  }

let open_list =
  M.[
    aaaaaaaaaaaaaaaa; bbbbbbbbbbbbbbbbbbbbb; cccccccccccccccccccc; dddddddddddd
  ]

let open_list =
  M.[
    aaaaaaaaaaaaaaaa; bbbbbbbbbbbbbbbbbbbbb;
    cccccccccccccccccccc; dddddddddd; eeeeeeeeeeeeeeeeeeeeeeeeee
  ]

let list =
  [ aaaaaaaaaaaaaaaa; bbbbbbbbbbbbbbbbbbbbb;
    cccccccccccccccccccc; dddddddddd; eeeeeeeeeeeeeeeeeeeeeeeeee
  ]

let open_array =
  M.[|aaaaaaaaaaaaaaaa; bbbbbbbbbbbbbbbbbbbbb; cccccccccccccccccccc; dddddd|]

let open_array =
  M.[|
    aaaaaaaaaaaaaaaa; bbbbbbbbbbbbbbbbbbbbb;
    cccccccccccccccccccc; dddddd; eeeeeeeeeeeeeeeeee
  |]

let f =
  function
    M.[aaaaaaaaaaaaaaaa; bbbbbbbbbbbbbbbbbbbbb; cccccccccccccccccccc; dddddddd]
  -> 1

let g =
  function
    M.{aaaaaaaaaaaaaaaa; bbbbbbbbbbbbbbbbbbbbb; cccccccccccccccccccc; dddddddd}
  -> 1

type closed =
  [<
    `Aaaaaaaaaaa | `Bbbbbbbbbbbbbbb
  | `Cccccccccccccc | `Dddddddddddd | `Eeeeeeeeeee
  ]

type opened =
  [>
    `Aaaaaaaaaaa | `Bbbbbbbbbbbbbbb
  | `Cccccccccccccc | `Dddddddddddd | `Eeeeeeeeeee
  ]

type exact =
  [ `Aaaaaaaaaaa | `Bbbbbbbbbbbbbbb
  | `Cccccccccccccc | `Dddddddddddd | `Eeeeeeeeeeeee
  ]

type exact_bar =
  [ | `Aaaaaaaaaaa | `Bbbbbbbbbbbbbbb
    | `Cccccccccccccc | `Dddddddddddd | `Eeeeeeeee
  ]

type obj =
  < aaaaaaaaaaaaaa : int; bbbbbbbbbbbbbbbbbb : int;
    cccccccccccccccc : int; dddddd : int
  >

type obj_open =
  <aaaaaaaaaaaaaa : int; bbbbbbbbbbbbbbbbbb : int; cccccccccccccccc : int; ..>

let override =
  {<
    aaaaaaaaaaaaaa = 1; bbbbbbbbbbbbbbbbbb = 2;
    cccccccccccccccc = 3; ddddddd = 4
  >}

let record_with =
  { base_record_value with
    aaaaaaaaaaaaaa = 1; bbbbbbbbbbbbbbbbbb = 2; ccccccc = 3
  }

module type S =
  sig
    val f :
      (module Aaaaaaaaaaaaaaaa with type t = bbbbbbbbbbbbbb and type u = ccccc)
      -> unit
  end

let package =
  (module Aaaaaaaaaaaaaaaaaaaaa : Bbbbbbbbbbbbbbbbbb with type t = cccccccccccc)

let f
    ~(aaaaaaaaaaaaaaaaaaaa
      : bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb * cccccccccccccccccccccccccccc
    )
  = x

let f =
  function
    effect
      Aaaaaaaaaaaaaaaaaaaaaaaaaaaaaa (bbbbbbbbbbbbbbbbbbbbb, ccccccccccccccc), k
  -> 1

(* Brackets where one element is on several lines, the others short. *)

let list_one =
  [ a;
    function_with_a_long_name
      argument_number_one argument_number_two
      argument_number_three argument_number_four
  ;
    b
  ]

let array_one =
  [|
    a;
    function_with_a_long_name
      argument_number_one argument_number_two
      argument_number_three argument_number_four
  ;
    b
  |]

let record_one =
  { a = 1;
    field =
      function_with_a_long_name
        argument_number_one argument_number_two
        argument_number_three argument_number_four
  ;
    c = 3
  }

let record_with_one =
  { base with
    field =
      function_with_a_long_name
        argument_number_one argument_number_two
        argument_number_three argument_number_four
  ;
    c = 3
  }

let record_with_one =
  { ( function_with_a_long_name
        argument_number_one argument_number_two
        argument_number_three argument_number_four
    )
  with
    field =
      function_with_a_long_name
        argument_number_one argument_number_two
        argument_number_three argument_number_four
  ;
    c = 3
  }

let tuple_one =
  ( a,
    function_with_a_long_name
      argument_number_one argument_number_two
      argument_number_three argument_number_four
    ,
    b
  )

let paren_one =
  ( function_with_a_long_name
      argument_number_one argument_number_two
      argument_number_three argument_number_four
  )

let index_one =
  matrix.%{
    a;
    function_with_a_long_name
      argument_number_one argument_number_two
      argument_number_three argument_number_four
  ;
    b
  }

let open_one =
  M.[
    a;
    function_with_a_long_name
      argument_number_one argument_number_two
      argument_number_three argument_number_four
  ;
    b
  ]

let override_one =
  object
    method m =
      {<
        a = 1;
        field =
          function_with_a_long_name
            argument_number_one argument_number_two
            argument_number_three argument_number_four
      ;
        c = 3
      >}
  end

let f =
  function
    [ a;
      { field_aaaaaaaaaaaaa; field_bbbbbbbbbbbbbbbbbbb;
        field_ccccccccccccccccc; field_dddddddddddd
      }
    ;
      b
    ]
  -> 1

type record_one =
  { a : int;
    field :
      aaaaaaaaaaaaaaaaaaaa -> bbbbbbbbbbbbbbbbbbbbbbbb
      -> cccccccccccccccccccc -> dddddddddddddddddddd
      -> e
  ;
    c : int;
  }

type obj_one =
  < a : int;
    meth :
      aaaaaaaaaaaaaaaaaaaa -> bbbbbbbbbbbbbbbbbbbbbbbb
      -> cccccccccccccccccccc -> dddddddddddddddddddd
      -> e
  ;
    c : int
  >

type variant_one =
  [ `A
  | `Long of
        aaaaaaaaaaaaaaaaaaaa * bbbbbbbbbbbbbbbbbbbbbbbb
      * cccccccccccccccccccc * dddddddddddddddddddd * e
  | `C
  ]

type variant_bar_one =
  [ | `A
    | `Long of
          aaaaaaaaaaaaaaaaaaaa * bbbbbbbbbbbbbbbbbbbbbbbb
        * cccccccccccccccccccc * dddddddddddddddddddd * e
    | `C
  ]

type closed_one =
  [<
    `A
  | `Long of
        aaaaaaaaaaaaaaaaaaaa * bbbbbbbbbbbbbbbbbbbbbbbb
      * cccccccccccccccccccc * dddddddddddddddddddd * e
  | `C
  ]

type args_one =
  ( a,
    aaaaaaaaaaaaaaaaaaaa -> bbbbbbbbbbbbbbbbbbbbbbbb
    -> cccccccccccccccccccc -> dddddddddddddddddddd
    -> e
  ,
    c
  ) t

class class_args_one =
  [ a,
    aaaaaaaaaaaaaaaaaaaa -> bbbbbbbbbbbbbbbbbbbbbbbb
    -> cccccccccccccccccccc -> dddddddddddddddddddd
    -> e
  ,
    c
  ] d

(* Labelled parameters and arguments with a constraint: the name glued to
   [~(] or [?(], the constraint on the next lines, [)] in the column of [~]. *)

let f
    ?(aaaaaaaaaaaaaaaaaaaa
      :   bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb
        * cccccccccccccccccccccccccccc * dddddddddddddddddddd
      = default_value
    )
    ()
  = x

let () =
  g
    ~(aaaaaaaaaaaaaaaaaaaa
      : bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb :> cccccccccccccccccccccccccccc * dddd
    )

let f
    ( a,
      ~(aaaaaaaaaaaaaaaaaaaa
        :   bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb
          * cccccccccccccccccccccccccccc * dddddddddddddddddddd
      )
    )
  = x

(* [begin] with a keyword after it ([begin fun], [begin if]) is on one line
   with the keyword, but not with another [begin], which would be hidden. *)
let begin_sequence () =
  begin
    begin match value with
    | Aaaaaaaaaaaaaaaaaaaa -> function_with_a_long_name argument_number_one
    | Bbbbbbbbbbbbbbbbbbbb -> function_with_a_long_name argument_number_two
    end;
    value
  end

(* On one line, the content of a bracket has no space around it, as in
   parentheses, in expressions, patterns, types and classes; a space stays
   where the tokens would be lexed otherwise ([\[ |], [< ..>], [< >]), next
   to a comment, and inside [begin end], whose brackets are words. *)
let one_line_list = [1; 2; 3]
let one_line_array = [|1; 2|]
let one_line_record = {x = 1; y = 2}
let one_line_record_with = {r with x = 1}
let one_line_nested = [{x = 1}; {x = 2}], [[|1|]; [||]], M.{x = 1}
let one_line_glued = [`A; `B], [|'a'; 'b'|], [-1; 1.], [|1.|], [!x], [{|s|}]
let one_line_comments = [ (* c *) a], [a (* c *) ]
let one_line_patterns ([a; b] | [|a; b|] | {x = a; _}) = a
let one_line_arguments = f [1] {x = 1} [|2|]
let one_line_begin = begin a end
let one_line_begin_symbols = begin -1 end, begin (f x) end, begin "s" end
let one_line_begin_brackets = begin [a] end, begin {x = 1} end, begin !x end
type one_line_record_type = {x : int; y : string}
type one_line_variant = [`A | `B of int]
type one_line_variant_bar = [ | `A | `B]
type one_line_variant_bounds = [<`A | `B > `A] * [>`A]
type one_line_variant_inherit = [<Token.any_kind] * [>t | `A]
type one_line_object = <m : int; n : string> * <m : int; ..> * < ..> * < >

class one_line_override =
  object
    val x = 1
    method copy = {<x = 2>}
    method copy_empty = {<>}
  end
