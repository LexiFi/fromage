(* The elements of a tuple are packed: as many per line as fit, an element on
   several lines on lines of its own. *)

let tuple =
  ( first_element, second_element, third_element, fourth_element
  , fifth_element, sixth_element, seventh_element
  )

let f =
  function
  | Exp_for
      ( for_
      , ext
      , index
      , equal
      , start
      , direction
      , stop
      , { left = do_;

          content = body;

          right = done_
        }
      )
  -> body
  | _ -> ()

(* Leading commas: [,] is laid out as a symmetric operator
   (expressions_operators.ml), glued to the element before it on its line,
   and starting the next lines. *)

(* 1. Without bracket: the first element indented by 2 from the commas. *)
let leading =
    first_element, second_element, third_element
  , fourth_element, fifth_element, sixth_element

(* 2. In a bracket: the commas in the column of the bracket. *)
let leading_bracket =
  f
    ( first_element, second_element, third_element
    , fourth_element, fifth_element, sixth_element
    )

(* 3. An element which is a chain of operators. *)
let leading_chain =
  (   aaaaaaaaaaaaaaaaaaaa + bbbbbbbbbbbbbbbbbbbbbbbbbb
    + cccccccccccccccccccccccccccccc
  , dddddddddddddddd
  , e
  )

(* 4. An element on several lines: after [, ] on its line. *)
let leading_long =
  ( aaaaaaaaaaaaaa
  , function_with_a_long_name
      argument_number_one argument_number_two argument_number_three
  , b
  )

(* 5. Labelled elements, on lines of their own (fields_in_lists.ml). *)
let leading_labels =
    ~aaaaaaaaaaaa:1
  , ~bbbbbbbbbbbbbbbbb:2
  , cccccccccccccc
  , ~dddddddddddd:(f x)
  , ~eeeeeeeeeeeeeeeeeeee

(* 6. Patterns, and [..] as a last element. *)
let
  ( aaaaaaaaaaaaaaaaaaaa, bbbbbbbbbbbbbbbbbbbbbbbbbb
  , cccccccccccccccccccccc, dddddddddddddddd, ..
  )
  = x

let leading_pattern =
  function
      aaaaaaaaaaaaaaaaaaaaaaa, bbbbbbbbbbbbbbbbbbbbbbbbbbbbbb
    , cccccccccccccccccccccc, dddddddddd
  -> ()
  | _ -> ()

(* 7. A tuple as an element of a list: it does not own the bracket, its
   commas are indented from it, as a chain of operators. *)
let leading_in_list =
  [   opening
    , Printf.sprintf
        "This '%s' is not closed." (Token.text state.tokens.(opening))
  ]

let leading_in_list_pattern =
  function
    [   aaaaaaaaaaaaaaaaaaaaaaaaaa, bbbbbbbbbbbbbbbbbbbbbbbbbbbbbb
      , ccccccccccccccccccccccccccc, ddddddddd
    ]
  -> ()
