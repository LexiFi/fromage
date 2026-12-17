(* [;;] is part of the item it ends, as [in] after [let]: after the item on
   one line, or else on the next line; the [;;] after it are on lines of their
   own. The item is on several lines, with blank lines around it, when it is
   on several lines with its [;;]. *)

(* 1. After a definition. *)
let x1 = 1;;
let y1 = 2

(* 2. Between top-level expressions. *)
let () = print_endline "a";;
;;
;;
;;

print_endline "b";;
print_endline "c";;

(* 3. Several [;;] in a row. *)
let x3 = 1;;
;;

let y3 = 2

(* 4. In a structure and a signature. *)
module M4 =
  struct
    let a = 1;;
    let b = 2;;
  end

module type S4 =
  sig
    val a : int;;
    val b : int;;
  end

;;

(* 5. With comments. *)
let x5 = 1;; (* after the [;;] *)
let y5 = 2 (* before the [;;] *) ;;

(* 6. Around an item on several lines. *)
let x6 = 1

let f6 =
  function_with_a_long_name
    argument_number_one argument_number_two argument_number_three
;;

let y6 = 2;;

function_with_a_long_name
  argument_number_one argument_number_two argument_number_three
;;

(* 7. With a blank line before the [;;] in the source, which is kept. *)
let x7 = 1

;;

let y7 = 2

(* 8. An item which fits only without its [;;]. *)
let x8 = 1

let item_which_fits_only_without_its_semicolons = 12345678901234567890123456789
;;

let y8 = 2

(* 9. With doc comments: the one after a [;;] documents the next item. *)
let x9 = 1;;
(** Documents [y9]. *)
let y9 = 2 (** Documents [y9] too. *) ;;

let z9 = 3
