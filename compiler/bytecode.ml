open Tast
open Instruction
open Types

(* The type checker has already rejected invalid programs, so failures here
   are compiler bugs. *)
let internal_error msg = failwith ("code generation: " ^ msg)

(* Struct name -> field names in declaration order (a field's index is its
   slot in the VM object). *)
let structs_table : (string, string list) Hashtbl.t = Hashtbl.create 32

let insert_struct (TStruct (_, name, _, fields)) =
  Hashtbl.replace structs_table name
    (List.map (fun (TStructField (_, n, _)) -> n) fields)

let field_index struct_name field =
  match Hashtbl.find_opt structs_table struct_name with
  | None -> internal_error ("unknown struct " ^ struct_name)
  | Some fields -> (
      match List.find_index (String.equal field) fields with
      | Some i -> i
      | None -> internal_error (Printf.sprintf "no field %s.%s" struct_name field))

let struct_name_of = function
  | T_obj (name, _) -> name
  | t -> internal_error ("field access on " ^ type_to_string t)

(* Function name -> VM function id; main is always 0. Every function gets its
   id before any code is generated, so calls may refer to later functions. *)
let functions_table : (string, int) Hashtbl.t = Hashtbl.create 32

let assign_function_ids funcs =
  Hashtbl.reset functions_table;
  let next = ref 1 in
  List.iter
    (fun (TFunc (_, name, _, _, _)) ->
      if name = "main" then Hashtbl.replace functions_table name 0
      else (
        Hashtbl.replace functions_table name !next;
        incr next))
    funcs

let function_id name =
  match Hashtbl.find_opt functions_table name with
  | Some id -> id
  | None -> internal_error ("unknown function " ^ name)

(* GET_FIELD instructions that walk [fields] starting from a value of type
   [start]; each field is paired with its own type. *)
let field_getters start fields =
  let _, code =
    List.fold_left
      (fun (owner, code) (field, field_type) ->
        (field_type, code @ [ GET_FIELD (field_index (struct_name_of owner) field) ]))
      (start, []) fields
  in
  code

(* All but the last element, and the last element, of a non-empty list. *)
let split_last l =
  match List.rev l with
  | last :: rest -> (List.rev rest, last)
  | [] -> internal_error "empty access path"

let default_value = function
  | T_int -> LOAD_CONST_I 0
  | T_float -> LOAD_CONST_F 0.0
  | T_bool -> LOAD_CONST_B false
  | T_char -> LOAD_CONST_C '\000'
  | T_string -> LOAD_CONST_S ""
  | T_array _ -> MAKE_ARRAY 0
  | T_obj _ | T_null | T_generic -> LOAD_CONST 0 (* null *)
  | T_void -> internal_error "variable of type void"

let binop_instruction : Ast.bop -> instruction = function
  | Add -> ADD
  | Sub -> SUBTRACT
  | Mult -> MULTIPLY
  | Div -> DIVIDE
  | Mod -> MOD
  | LessThan -> CMPLT
  | GreaterThan -> CMPGT
  | LessThanEq -> CMPLE
  | GreaterThanEq -> CMPGE
  | BEquals -> CMPEQ
  | BNequals -> CMPNEQ
  | BAnd | BOr -> internal_error "&& and || are compiled as jumps"

let gen_identifier vars = function
  | TVar (v, _) -> [ LOAD_VAR (Table.get vars v) ]
  | TObjField (v, t, fields) -> LOAD_VAR (Table.get vars v) :: field_getters t fields

let rec gen_expr vars = function
  | TNull _ -> [ LOAD_CONST 0 ]
  | TInput _ -> [ INPUT ]
  | TNum (_, i) -> [ LOAD_CONST_I i ]
  | TFNum (_, f) -> [ LOAD_CONST_F f ]
  | TBool (_, b) -> [ LOAD_CONST_B b ]
  | TStr (_, s) -> [ LOAD_CONST_S s ]
  | TIdentifier (_, id) -> gen_identifier vars id
  | TArray (_, _, elements) ->
      (* MAKE_ARRAY pops the first element first. *)
      List.concat_map (gen_expr vars) (List.rev elements)
      @ [ MAKE_ARRAY (List.length elements) ]
  | TArrayAccess (_, _, (id, indices)) -> gen_array_path vars id indices
  | TArrayDec (_, _, dec) -> gen_array_dec dec
  | TAssignCall (_, (name, _, args)) -> gen_call vars name args
  | TNot (_, e) -> gen_expr vars e @ [ NOT ]
  | TNeg (_, e) -> gen_expr vars e @ [ NEG ]
  (* Short-circuit: if the left operand decides the result, jump over the
     right operand leaving it on the stack; otherwise pop it and evaluate the
     right operand. *)
  | TBinop (_, _, BAnd, x, y) ->
      let rhs = gen_expr vars y in
      gen_expr vars x @ [ JUMP_IF_FALSE_OR_POP (List.length rhs) ] @ rhs
  | TBinop (_, _, BOr, x, y) ->
      let rhs = gen_expr vars y in
      gen_expr vars x @ [ JUMP_IF_TRUE_OR_POP (List.length rhs) ] @ rhs
  | TBinop (_, _, op, x, y) -> gen_expr vars x @ gen_expr vars y @ [ binop_instruction op ]
  | TStructInit (_, name, _, fields) ->
      MAKE_OBJECT (List.length (Hashtbl.find structs_table name))
      :: List.concat_map
           (fun (field, _, e) -> gen_expr vars e @ [ SET_FIELD (field_index name field) ])
           fields

(* Load id[i1]...[in]. *)
and gen_array_path vars id indices =
  gen_identifier vars id
  @ List.concat_map (fun i -> gen_expr vars i @ [ LOAD_FROM_ARRAY ]) indices

(* `T[d1][d2]...[dn]`: the outermost array has d1 elements. MAKE_EMPTY_ARRAY
   copies a nested array fill value into each slot, so rows are not shared. *)
and gen_array_dec dec =
  let rec dims acc = function
    | TSingleDim (t, n) -> (t, n :: acc)
    | TMultiDim (d, n) -> dims (n :: acc) d
  in
  let base, sizes = dims [] dec in
  default_value base :: List.rev_map (fun n -> MAKE_EMPTY_ARRAY n) sizes

(* Arguments are pushed last to first: CALL pops them into parameter slots
   0, 1, ... *)
and gen_call vars name args =
  List.concat_map (gen_expr vars) (List.rev args)
  @ [ CALL (function_id name, List.length args) ]

(* Replace the BREAK/CONTINUE placeholders left in a loop body by jumps.
   Targets are positions relative to the start of [body]. Nested loops have
   already resolved their own placeholders. *)
let resolve_loop_jumps body ~break_target ~continue_target =
  List.mapi
    (fun i instruction ->
      match instruction with
      | BREAK -> JUMP (break_target - i - 1)
      | CONTINUE -> JUMP (continue_target - i - 1)
      | other -> other)
    body

let rec gen_stmt vars = function
  | TDeclare (_, (name, t, init)) ->
      let value = match init with Some e -> gen_expr vars e | None -> [ default_value t ] in
      value @ [ STORE_VAR (Table.insert vars name) ]
  | TAssign (_, (TVar (name, _), _, e)) -> gen_expr vars e @ [ STORE_VAR (Table.get vars name) ]
  | TAssign (_, (TObjField (v, t, fields), _, e)) ->
      (* Load the object owning the last field, then SET_FIELD (which pushes
         the object back, so pop it). *)
      let path, (field, _) = split_last fields in
      let owner = match List.rev path with [] -> t | (_, ft) :: _ -> ft in
      (LOAD_VAR (Table.get vars v) :: field_getters t path)
      @ gen_expr vars e
      @ [ SET_FIELD (field_index (struct_name_of owner) field); POP ]
  | TArrayAssign (_, ((id, indices), e)) ->
      (* STORE_TO_ARRAY pops the array, then the index, then the value, and
         pushes the array back. *)
      let path, last = split_last indices in
      gen_expr vars e @ gen_expr vars last @ gen_array_path vars id path @ [ STORE_TO_ARRAY; POP ]
  | TPrint (_, e) -> gen_expr vars e @ [ PRINT ]
  | TPrintln (_, e) -> gen_expr vars e @ [ PRINTLN ]
  | TIf (_, cond, then_block, else_block) -> (
      let then_code = gen_block vars then_block in
      match else_block with
      | None -> gen_expr vars cond @ [ JUMP_TRUE (List.length then_code) ] @ then_code
      | Some block ->
          let else_code = gen_block vars block in
          gen_expr vars cond
          @ [ JUMP_TRUE (List.length then_code + 1) ]
          @ then_code
          @ [ JUMP (List.length else_code) ]
          @ else_code)
  | TWhile (_, cond, body) ->
      (* test: cond; JUMP_TRUE end; body; JUMP test; end: *)
      (* break goes past the final JUMP; continue goes back to the test. *)
      let body_code = gen_block vars body in
      let body_length = List.length body_code in
      let test_code = gen_expr vars cond @ [ JUMP_TRUE (body_length + 1) ] in
      let body_code =
        resolve_loop_jumps body_code ~break_target:(body_length + 1)
          ~continue_target:(-List.length test_code)
      in
      test_code @ body_code @ [ JUMP (-(List.length test_code + List.length body_code + 1)) ]
  | TFor (_, init, cond, update, body) ->
      (* init; test: [cond; JUMP_TRUE end]; body; update; JUMP test; end: *)
      Table.enter vars;
      let init_code = Option.fold ~none:[] ~some:(gen_stmt vars) init in
      let body_code = gen_block vars body in
      let update_code = Option.fold ~none:[] ~some:(gen_stmt vars) update in
      let loop_length = List.length body_code + List.length update_code in
      (* break goes past the final JUMP; continue runs the update. *)
      let body_code =
        resolve_loop_jumps body_code ~break_target:(loop_length + 1)
          ~continue_target:(List.length body_code)
      in
      let test_code =
        match cond with
        | Some c -> gen_expr vars c @ [ JUMP_TRUE (loop_length + 1) ]
        | None -> []
      in
      Table.leave vars;
      init_code @ test_code @ body_code @ update_code
      @ [ JUMP (-(List.length test_code + loop_length + 1)) ]
  | TCall (_, (name, t, args)) ->
      gen_call vars name args @ if t = T_void then [] else [ POP ]
  | TReturn (_, e) -> gen_expr vars e @ [ RETURN ]
  | TPass _ -> []
  | TBreak _ -> [ BREAK ]
  | TContinue _ -> [ CONTINUE ]

and gen_block vars block =
  Table.enter vars;
  let code = List.concat_map (gen_stmt vars) block in
  Table.leave vars;
  code

let gen_function (TFunc (_, name, _, params, body)) =
  let vars = Table.create () in
  List.iter (fun (_, param, _) -> ignore (Table.insert vars param)) params;
  (MAKE_FUNCTION (function_id name, List.length params) :: gen_block vars body) @ [ HALT ]

let gen_bytecode ((structs, funcs) : t_structs * t_funcs) =
  Hashtbl.reset structs_table;
  List.iter insert_struct structs;
  assign_function_ids funcs;
  List.concat_map gen_function funcs
