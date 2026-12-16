(* Binders in packed lists: when the elements of a list (arguments, elements
   of a list, an array or a tuple, fields of a record, operands, parameters)
   are not all on one line, an element which binds names over a body ([fun],
   [function], [match], [try], [let], [let*], [for], [functor]) is on lines
   of its own, as an element on several lines; the others are packed. *)

(* 1. Fields of a record. *)
let x1 =
  { aaaaaaa = (fun x -> reasonably_short body);
    bbbbbbb = (fun x -> reasonably_short body);
    c = (fun x -> reasonably_short body);
    d = (fun x -> reasonably_short body)
  }

(* 1b. Among other fields, which are one per line as the fields of any
   record (fields_in_lists.ml). *)
let x1_mixed =
  { aaaa = 1;
    bbbbb = 2;
    ccccc = 3;
    on_change = (fun value -> print_endline value);
    ddddd = 4;
    eeeee = 5;
    fffff = 6
  }

(* 1c. All the fields on one line: the binders too. *)
let x1_line = {aaaa = 1; on_change = (fun value -> print_endline value)}

(* 2. Arguments. *)
let x2 =
  repeat
    state
    (fun kind -> kind = `AND)
    (fun state -> declaration state (type_parameters state))

(* 2b. Labelled. *)
let x2_labelled =
  check_sources
    ~budget:500
    ~name:(fun ~kind filename _ -> filename ^ kind)
    ~mutants_only:false ~extra source

(* 2c. A binder inside an argument. *)
let x2_inside =
  Printf.printf
    "%s %s\n" first_argument
    (String.concat ", " (List.map (fun part -> part ^ ".part") parts))
    last_argument

(* 2d. All the arguments on the line of the function: the binders too. *)
let x2_line = List.fold_left (fun acc x -> acc + x) 0 values

(* 2e. All the arguments on the line after the function: the binders too. *)
let x2_next_line =
  Mymodule.my_function
    arg1 arg2 ~f:(fun x -> x + 1) ~g:(fun y -> y * 2) ~h:(fun z -> z - 3)

(* 2f. Each binder. *)
let x2_binders =
  f
    aaaaaaaaaa
    (function A -> 1)
    bbbbbbbbbb
    (match v with A -> 1)
    (try f x with E -> 0)
    cccccc
    (for i = 1 to 2 do () done)
    dddddd

(* 3. Parameters: a default value which binds names. *)
let x3
    ~name ~verbose
    ?(on_error = fun e -> prerr_endline e)
    ~retries ~timeout_seconds ~output_dir
  = ()

(* 4. Elements of a list, an array, a tuple. *)
let x4 =
  [ Some 1; None; Some (f x);
    Some (fun x -> x);
    None; Some 3; None; Some 4; None; Some 5; None
  ]

let x4_array =
  [|
    List.map (fun x -> x + 1) l1;
    List.map succ l2; List.map pred l3; List.rev l4; List.tl l5
  |]

let x4_tuple =
  ( aaaaaaaaaaa, bbbbbbbbbbbbbb,
    (fun x -> x + 1),
    cccccccccccccc, dddddddddddd, eeeeeeeee
  )

(* 5. Operands. *)
let x5 =
    values
  |> List.filter (fun value -> value > 0)
  |> List.map string_of_int |> String.concat ", "

(* 6. Functor arguments: a structure, which binds names. *)
module X6 =
  F
    (struct let x = 1 end)
    (G) (H) (Iiiiiiiiiiiiiiiiiiiiiiii) (Jjjjjjjjjjjjjjjjjjjjjjjj) (K)

(* 7. No binder, packed: conditionals, sequences, nested applications,
   constructors, [lazy]. *)
let x7 =
  [ (if condition then 1 else 2); (a; b); f (g x) (h y);
    Some (Some x); lazy (compute x); assert_ok x
  ]

(* 8. Patterns and types, which bind no names over a body, packed. *)
let x8 =
  function
    A | B | C (x, y) | D {f; g} | E (Some (_, z))
    | F | G | H | I | J | K | L | M
  -> 0
  | _ -> 1

type x8 =
  < id : 'a. 'a -> 'a; size : int; name : string;
    on_change : string -> unit; parent : x8 option
  >
