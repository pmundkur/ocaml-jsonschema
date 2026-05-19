(** Format validator: uuid. *)

let is_hex = function
  | '0' .. '9' | 'a' .. 'f' | 'A' .. 'F' -> true
  | _ -> false

let check_uuid s =
  let len = String.length s in
  if len <> 36 then false
  else
    let ok = ref true in
    for i = 0 to len - 1 do
      let c = s.[i] in
      let valid = match i with 8 | 13 | 18 | 23 -> c = '-' | _ -> is_hex c in
      if not valid then ok := false
    done;
    !ok
