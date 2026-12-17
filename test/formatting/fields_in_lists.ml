(* Fields in packed lists: when the elements of a list are not all on one
   line, an element which introduces a field name (a field of a record with
   a value, a labelled element of a tuple or domain of an arrow type) is on
   lines of its own, as an element which binds names (binders_in_lists.ml);
   punned fields ([x],
   [~x]) introduce no name, and are packed. A field counts in the list of its
   bracket only: a record in a list or in the arguments of a function is
   packed with the others. *)

(* 1. Fields of a record: all on one line, or one per line. *)
let x1 = {x = 1; y = 2}

let x1_lines =
  { aaaaaaa = 1;
    bbbbbbbb = 2;
    cccccccc = 3;
    dddddddd = 4;
    eeeeeeee = 5;
    ffffffff = 6
  }

(* 1b. Punned fields, which introduce no name: packed, also with a type or
   among other fields. *)
let x1_punned =
  { aaaaaaa; bbbbbbbbbb; ccccccccc; ddddddddd;
    eeeeeeee; ffffffff; ggggggggg; hhh
  }

let x1_mixed =
  { aaaaaaa;
    bbbbbbbbbb = 1;
    ccccccccc; ddddddddd; eeeeeeee; M.ffffffff; ggggggggg : int; hhh
  }

let x1_binder =
  { a; b; c; d; e; f; g;
    h = (fun x -> looooooong bodyyyy; print "hello"; does_not fit)
  }

(* 1c. After [with]: the fields on one line when they fit on it. *)
let x1_with =
  { base_record_value with
    aaaaaaaaaaaaaa = 1; bbbbbbbbbbbbbbbbbb = 2; cccccccccc = 3
  }

(* 1d. A record in a field. *)
let x1_nested =
  { outer = {inner_a = 1; inner_b = 2};
    other = 3;
    third_field = 4;
    fourth_field = 5
  }

(* 2. Records in a list and in arguments: packed. *)
let x2 =
  [{x = 1; y = 2}; {x = 3; y = 4}; {x = 5; y = 6}; {x = 7; y = 8}; {x = 9}]

let x2_argument =
  f
    {x = 1; y = 2} aaaaaaaaaaaaaaaaaaaaaaa
    bbbbbbbbbbbbbbbbbbbbbbbbbbb ccccccccccccccc

(* 3. Record patterns, record types, inline records. *)
let x3_punned
    { aaaaaaaaaa; bbbbbbbbbbbbb; cccccccccccc;
      ddddddddddddd = d;
      eeeeeeeeeeee; ffffff; _
    }
  = d

let x3
    { aaaaaaaaaa = a;
      bbbbbbbbbbbbb = b;
      cccccccccccc = c;
      ddddddddddddd = d;
      eeeeeeeeeeee = e;
      _
    }
  = a

type x3 =
  { aaaaaaaaaa : int;
    bbbbbbbbbbbbb : string;
    cccccccccccc : float;
    dddddd : unit
  }

type x3_inline =
    A of
      { aaaaaaaaaa : int;
        bbbbbbbbbbbbb : string;
        cccccccccccc : float;
        dd : unit
      }

(* 4. Labelled elements of tuples: on lines of their own, the others
   packed, punned ones included. *)
let x4 =
  ( ~aaaaaaaaaaa:1
  , ~bbbbbbbbbbbbbb:2
  , cccccccccccccc, ddddddddddd
  , ~eeeeeeeeeeeeeeeeeee:3
  )

let x4_line = ~x:1, ~y:2

let x4_pattern
    ( ~aaaaaaaaaaaaaa:a
    , ~bbbbbbbbbbbbbbbb:b
    , cccccccccccccccc, ~ddddddddddddddd, ~eeeeeee
    )
  = a

type x4 =
    aaaaaaaaaaa:int
  * bbbbbbbbbbbbbbb:string
  * cccccccccccc
  * dddddddddddddd:float list

let x4_argument =
  f
    (~x:1, ~y:2) aaaaaaaaaaaaaaaaaaaaaaaaaaa
    bbbbbbbbbbbbbbbbbbbbbbbbbbbb cccccccccccc

let x4_punned =
  ( ~aaaaaaaaaaa, ~bbbbbbbbbbbbbb, cccccccccccccc, ddddddddddd
  , ~eeeeeeeee:3
  , ~(fffff : int)
  )

let x4_pattern_punned
    ( ~aaaaaaaaaaaaaa
    , ~bbbbbbbbbbbbbbbb:b
    , cccccccccccccccc, ~ddddddddddddddd, ~eeeeeee, ..
    )
  = b

(* 5. Labelled domains of arrow types ([x:t], [?x:t]): on lines of their
   own, the others packed. *)
type t5 =
  a:aaaaaaaaaaaaaaaaaaaa
  -> b:bbbbbbbbbbbbbbbbbbbbbbbb
  -> c:cccccccccccccccccccc
  -> d:dddddddddddddddddddd
  -> e

type t5_mixed =
  ?a:aaaaaaaaaaaaaaaaaaaa
  -> bbbbbbbbbbbbbbbbbbbbbbbb -> cccccccccccccccccccc
  -> d:dddddddddddddddddddd
  -> e

type t5_short = a:int -> b:int -> c
