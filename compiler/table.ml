(* Maps a function's variable names to local slots. Blocks open nested scopes,
   so sibling blocks can declare the same name; slots are never reused, so
   each declaration gets its own slot. *)

type t = { mutable scopes : (string, int) Hashtbl.t list; mutable next : int }

let create () = { scopes = [ Hashtbl.create 16 ]; next = 0 }
let enter t = t.scopes <- Hashtbl.create 8 :: t.scopes
let leave t = t.scopes <- List.tl t.scopes

let insert t name =
  let slot = t.next in
  t.next <- slot + 1;
  Hashtbl.replace (List.hd t.scopes) name slot;
  slot

let get t name =
  let rec find = function
    | [] -> failwith ("code generation: unknown variable " ^ name)
    | scope :: outer -> (
        match Hashtbl.find_opt scope name with
        | Some slot -> slot
        | None -> find outer)
  in
  find t.scopes
