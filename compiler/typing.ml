(* Type checking: Ast -> Tast. Every error raises [Type_error]. *)

open Tast
open Types

exception Type_error of Lexing.position option * string

let error ?loc fmt = Printf.ksprintf (fun msg -> raise (Type_error (loc, msg))) fmt

type ctx = {
  funcs : Ast.func list;
  structs : Ast._struct list;
  return_type : type_expr; (* of the function being checked *)
  in_loop : bool; (* break and continue are allowed *)
  generic : bool; (* inside a generic function or struct *)
}

(* Variables in scope: each block works on a copy, so its declarations are
   dropped when it ends. *)
type env = (string, type_expr) Hashtbl.t

(* --- Definitions -------------------------------------------------------- *)

let find_struct ?loc ctx name =
  match List.find_opt (fun (Ast.Struct (_, n, _, _)) -> n = name) ctx.structs with
  | Some s -> s
  | None -> error ?loc "Undefined struct %s" name

let find_func ?loc ctx name =
  match List.find_opt (fun (Ast.Func (_, n, _, _, _, _)) -> n = name) ctx.funcs with
  | Some f -> f
  | None -> error ?loc "Undefined function %s" name

let unwrap ?loc = function Ok x -> x | Error e -> error ?loc "%s" e

(* The struct definition for an object type, with its type parameter
   substituted into the field types. *)
let instantiated_struct ?loc ctx name type_param =
  unwrap ?loc
    (Generics.instantiate_maybe_generic_struct_def type_param
       (find_struct ?loc ctx name))

(* The type of field [field] of struct [name], given its (instantiated)
   field definitions. *)
let lookup_field ?loc name fields field =
  match List.find_opt (fun (Ast.StructField (_, n, _)) -> n = field) fields with
  | Some (Ast.StructField (_, _, t)) -> t
  | None -> error ?loc "Struct %s has no field %s" name field

let field_type ?loc ctx owner field =
  match owner with
  | T_obj (name, type_param) ->
      let (Ast.Struct (_, _, _, fields)) = instantiated_struct ?loc ctx name type_param in
      lookup_field ?loc name fields field
  | t -> error ?loc "Unable to get field %s of non-object value of type %s" field (type_to_string t)

(* Reject types that name undefined structs, or use the type parameter
   outside a generic function or struct. *)
let rec check_type ?loc ctx = function
  | T_obj (name, param) ->
      ignore (find_struct ?loc ctx name);
      Option.iter (check_type ?loc ctx) param
  | T_array t -> check_type ?loc ctx t
  | T_generic when not ctx.generic ->
      error ?loc "Use of generic type outside a generic function or struct"
  | _ -> ()

(* Report the first name that appears twice in [(loc, name)] pairs. *)
let check_unique describe names =
  let seen = Hashtbl.create 16 in
  List.iter
    (fun (loc, name) ->
      if Hashtbl.mem seen name then error ~loc "%s" (describe name);
      Hashtbl.add seen name ())
    names

(* --- Type relations ----------------------------------------------------- *)

(* Can a value of type [source] be stored where [target] is expected? null
   fits any struct or array type and an empty array literal any array type,
   at any depth: [[null]] fits Node[][]. *)
let rec assignable ~target source =
  target = source
  ||
  match (target, source) with
  | (T_obj _ | T_array _), T_null -> true
  | T_array _, T_array T_void -> true
  | T_array t, T_array s -> assignable ~target:t s
  | _ -> false

let expect_assignable ?loc what ~target source =
  if not (assignable ~target source) then
    error ?loc "%s\nExpected: %s\nGot: %s" what (type_to_string target) (type_to_string source)

let comparable a b =
  a <> T_void && b <> T_void && (assignable ~target:a b || assignable ~target:b a)

(* The type of an array literal's elements: the one element type every other
   element (null, empty arrays, ...) is assignable to. *)
let join ?loc a b =
  if assignable ~target:a b then a
  else if assignable ~target:b a then b
  else
    error ?loc "Array contains values of more than one type: %s, %s" (type_to_string a)
      (type_to_string b)

let rec nth_array_layer ?loc t n =
  if n = 0 then t
  else
    match t with
    | T_array t' -> nth_array_layer ?loc t' (n - 1)
    | t -> error ?loc "Unable to index value of type %s" (type_to_string t)

(* --- Expressions -------------------------------------------------------- *)

let lookup_var ?loc (env : env) name =
  match Hashtbl.find_opt env name with
  | Some t -> t
  | None -> error ?loc "Unable to find variable %s" name

let type_identifier ?loc ctx env = function
  | Ast.Var v ->
      let t = lookup_var ?loc env v in
      (TVar (v, t), t)
  | Ast.ObjField (v, fields) ->
      let var_type = lookup_var ?loc env v in
      let typed_fields, last_type =
        List.fold_left
          (fun (acc, owner) field ->
            let t = field_type ?loc ctx owner field in
            ((field, t) :: acc, t))
          ([], var_type) fields
      in
      (TObjField (v, var_type, List.rev typed_fields), last_type)

(* Result type of a binary operator on two operands of type [t], if allowed. *)
let binop_result op t =
  match (op, t) with
  | Ast.Add, (T_int | T_float | T_string) -> Some t
  | (Ast.Sub | Mult | Div), (T_int | T_float) -> Some t
  | Mod, T_int -> Some t
  | (LessThan | GreaterThan | LessThanEq | GreaterThanEq), (T_int | T_float) -> Some T_bool
  | (BAnd | BOr), T_bool -> Some T_bool
  | _ -> None

let rec type_expr ctx env expr =
  match expr with
  | Ast.Null loc -> (TNull loc, T_null)
  | Input loc -> (TInput loc, T_int)
  | Num (loc, i) -> (TNum (loc, i), T_int)
  | FNum (loc, f) -> (TFNum (loc, f), T_float)
  | Bool (loc, b) -> (TBool (loc, b), T_bool)
  | Str (loc, s) -> (TStr (loc, s), T_string)
  | Identifier (loc, id) ->
      let typed, t = type_identifier ~loc ctx env id in
      (TIdentifier (loc, typed), t)
  | Array (loc, elements) ->
      let typed = List.map (type_expr ctx env) elements in
      let element_type =
        match List.map snd typed with
        | [] -> T_void
        | t :: ts -> List.fold_left (join ~loc) t ts
      in
      let t = T_array element_type in
      (TArray (loc, t, List.map fst typed), t)
  | ArrayAccess (loc, access) ->
      let typed, t = type_array_access ~loc ctx env access in
      (TArrayAccess (loc, t, typed), t)
  | ArrayDec (loc, dec) ->
      let rec go = function
        | Ast.SingleDim (t, n) ->
            check_type ~loc ctx t;
            (TSingleDim (t, n), T_array t)
        | MultiDim (d, n) ->
            let d', t = go d in
            (TMultiDim (d', n), T_array t)
      in
      let typed, t = go dec in
      (TArrayDec (loc, t, typed), t)
  | Neg (loc, Num (_, i)) -> (TNum (loc, -i), T_int)
  | Neg (loc, FNum (_, f)) -> (TFNum (loc, -.f), T_float)
  | Neg (loc, e) ->
      let typed, t = type_expr ctx env e in
      if t <> T_int && t <> T_float then
        error ~loc "Unable to negate value of type %s" (type_to_string t);
      (TNeg (loc, typed), t)
  | Not (loc, e) ->
      let typed, t = type_expr ctx env e in
      if t <> T_bool then error ~loc "Operand of ! must be bool, got %s" (type_to_string t);
      (TNot (loc, typed), T_bool)
  | Binop (loc, op, l, r) -> (
      let typed_l, lt = type_expr ctx env l in
      let typed_r, rt = type_expr ctx env r in
      let mismatch () =
        error ~loc "LHS and RHS of binary operation do not match\nLHS: %s\nRHS: %s"
          (type_to_string lt) (type_to_string rt)
      in
      match op with
      | BEquals | BNequals ->
          if not (comparable lt rt) then mismatch ();
          (TBinop (loc, lt, op, typed_l, typed_r), T_bool)
      | _ when lt <> rt -> mismatch ()
      | _ -> (
          match binop_result op lt with
          | Some t -> (TBinop (loc, lt, op, typed_l, typed_r), t)
          | None ->
              error ~loc "Unable to perform binary operation on given type\nGot: %s"
                (type_to_string lt)))
  | AssignCall (loc, name, type_param, args) ->
      let call, t = type_call ~loc ctx env name type_param args in
      (TAssignCall (loc, call), t)
  | StructInit (loc, name, type_param, fields) ->
      Option.iter (check_type ~loc ctx) type_param;
      let t = T_obj (name, type_param) in
      let (Ast.Struct (_, _, _, defined)) = instantiated_struct ~loc ctx name type_param in
      check_unique
        (Printf.sprintf "Field %s initialised twice")
        (List.map (fun (field, _) -> (loc, field)) fields);
      let typed_fields =
        List.map
          (fun (field, e) ->
            let expected = lookup_field ~loc name defined field in
            let typed, et = type_expr ctx env e in
            expect_assignable ~loc
              (Printf.sprintf "Field %s does not match its declared type" field)
              ~target:expected et;
            (field, expected, typed))
          fields
      in
      (TStructInit (loc, name, t, typed_fields), t)

and type_array_access ?loc ctx env (id, indices) =
  let typed_id, id_type = type_identifier ?loc ctx env id in
  let typed_indices =
    List.map
      (fun i ->
        let typed, t = type_expr ctx env i in
        if t <> T_int then error ?loc "Array index must be int, got %s" (type_to_string t);
        typed)
      indices
  in
  ((typed_id, typed_indices), nth_array_layer ?loc id_type (List.length indices))

and type_call ?loc ctx env name type_param args =
  Option.iter (check_type ?loc ctx) type_param;
  let (Ast.Func (_, _, _, return_type, params, _)) =
    unwrap ?loc
      (Generics.instantiate_maybe_generic_function_def type_param (find_func ?loc ctx name))
  in
  if List.length params <> List.length args then
    error ?loc "Function %s expects %d argument(s), got %d" name (List.length params)
      (List.length args);
  let typed_args =
    List.map2
      (fun (_, param, expected) arg ->
        let typed, t = type_expr ctx env arg in
        expect_assignable ?loc
          (Printf.sprintf "Argument %s of %s has the wrong type" param name)
          ~target:expected t;
        typed)
      params args
  in
  ((name, return_type, typed_args), return_type)

(* --- Statements --------------------------------------------------------- *)

let rec type_stmt ctx env stmt =
  match stmt with
  | Ast.Declare (loc, name, annotation, init) ->
      if Hashtbl.mem env name then error ~loc "Variable, %s, declared twice" name;
      Option.iter (check_type ~loc ctx) annotation;
      let t, typed_init =
        match (annotation, init) with
        | Some t, Some e ->
            let typed, et = type_expr ctx env e in
            expect_assignable ~loc "Annotated type does not match expression" ~target:t et;
            (t, Some typed)
        | Some t, None -> (t, None)
        | None, Some e ->
            let typed, et = type_expr ctx env e in
            if et = T_null then
              error ~loc "Unable to infer the type of null; add a type annotation to %s" name;
            (et, Some typed)
        | None, None ->
            error ~loc "Variable declaration needs a type or an initial value"
      in
      if t = T_void then error ~loc "Variable %s cannot have type void" name;
      Hashtbl.replace env name t;
      TDeclare (loc, (name, t, typed_init))
  | Assign (loc, id, e) ->
      let typed_id, t = type_identifier ~loc ctx env id in
      let typed, et = type_expr ctx env e in
      expect_assignable ~loc "Assignment type does not match variable type" ~target:t et;
      TAssign (loc, (typed_id, t, typed))
  | ArrayAssign (loc, access, e) ->
      let typed_access, t = type_array_access ~loc ctx env access in
      let typed, et = type_expr ctx env e in
      expect_assignable ~loc "Array element assignment type mismatch" ~target:t et;
      TArrayAssign (loc, (typed_access, typed))
  | Print (loc, e) -> TPrint (loc, type_printable ~loc ctx env e)
  | Println (loc, e) -> TPrintln (loc, type_printable ~loc ctx env e)
  | If (loc, cond, then_block, else_block) ->
      let typed_cond = type_condition ~loc ctx env cond in
      TIf
        (loc, typed_cond, type_block ctx env then_block, Option.map (type_block ctx env) else_block)
  | While (loc, cond, body) ->
      let typed_cond = type_condition ~loc ctx env cond in
      TWhile (loc, typed_cond, type_block { ctx with in_loop = true } env body)
  | For (loc, init, cond, update, body) ->
      (* The loop has its own scope (for the init variable); the body is a
         further nested scope. *)
      let env = Hashtbl.copy env in
      let typed_init = Option.map (type_stmt ctx env) init in
      let typed_cond = Option.map (type_condition ~loc ctx env) cond in
      let typed_body = type_block { ctx with in_loop = true } env body in
      let typed_update = Option.map (type_stmt ctx env) update in
      TFor (loc, typed_init, typed_cond, typed_update, typed_body)
  | Call (loc, name, type_param, args) ->
      let call, _ = type_call ~loc ctx env name type_param args in
      TCall (loc, call)
  | Return (loc, e) ->
      let typed, t = type_expr ctx env e in
      if ctx.return_type = T_void then error ~loc "A void function cannot return a value";
      expect_assignable ~loc "Wrong return type" ~target:ctx.return_type t;
      TReturn (loc, typed)
  | Pass loc -> TPass loc
  | Break loc ->
      if not ctx.in_loop then error ~loc "break outside of a loop";
      TBreak loc
  | Continue loc ->
      if not ctx.in_loop then error ~loc "continue outside of a loop";
      TContinue loc

and type_printable ~loc ctx env e =
  let typed, t = type_expr ctx env e in
  if t = T_void then error ~loc "Unable to print a void value";
  typed

and type_condition ~loc ctx env cond =
  let typed, t = type_expr ctx env cond in
  if t <> T_bool then
    error ~loc "Condition is not boolean\nGot: %s\nRequired: bool" (type_to_string t);
  typed

and type_block ctx env block =
  let env = Hashtbl.copy env in
  List.map (type_stmt ctx env) block

(* Does every path through the block end in a return? *)
let rec block_returns block = List.exists stmt_returns block

and stmt_returns = function
  | Ast.Return _ -> true
  | If (_, _, then_block, Some else_block) -> block_returns then_block && block_returns else_block
  (* A loop without an exit condition can only be left by returning, unless
     it contains a break of its own. *)
  | For (_, _, None, _, body) | While (_, Bool (_, true), body) -> not (block_breaks body)
  | _ -> false

(* Can the block break out of the loop it is directly in? Breaks inside
   nested loops belong to those loops. *)
and block_breaks block = List.exists stmt_breaks block

and stmt_breaks = function
  | Ast.Break _ -> true
  | If (_, _, then_block, else_block) ->
      block_breaks then_block || Option.fold ~none:false ~some:block_breaks else_block
  | _ -> false

(* --- Definitions -------------------------------------------------------- *)

let type_func funcs structs (Ast.Func (loc, name, generic, return_type, params, body)) =
  let ctx = { funcs; structs; return_type; in_loop = false; generic = generic <> None } in
  check_type ~loc ctx return_type;
  check_unique
    (Printf.sprintf "Function parameter %s declared twice")
    (List.map (fun (loc, param, _) -> (loc, param)) params);
  let env = Hashtbl.create 16 in
  List.iter
    (fun (loc, param, t) ->
      check_type ~loc ctx t;
      Hashtbl.add env param t)
    params;
  let typed_body = type_block ctx env body in
  if return_type <> T_void && not (block_returns body) then
    error ~loc "Function %s does not return a value on every path" name;
  TFunc (loc, name, return_type, params, typed_body)

let type_struct funcs structs (Ast.Struct (loc, name, generic, fields)) =
  let ctx = { funcs; structs; return_type = T_void; in_loop = false; generic = generic <> None } in
  check_unique
    (Printf.sprintf "Struct %s has two fields named %s" name)
    (List.map (fun (Ast.StructField (loc, field, _)) -> (loc, field)) fields);
  let typed_fields =
    List.map
      (fun (Ast.StructField (loc, field, t)) ->
        check_type ~loc ctx t;
        TStructField (loc, field, t))
      fields
  in
  let param = Option.map (fun Ast.Generic -> T_generic) generic in
  TStruct (loc, name, T_obj (name, param), typed_fields)

let type_program ((structs, funcs) : Ast.prog) : t_prog =
  check_unique
    (Printf.sprintf "Struct %s is defined more than once")
    (List.map (fun (Ast.Struct (loc, n, _, _)) -> (loc, n)) structs);
  check_unique
    (Printf.sprintf "Function %s is defined more than once")
    (List.map (fun (Ast.Func (loc, n, _, _, _, _)) -> (loc, n)) funcs);
  (match List.find_opt (fun (Ast.Func (_, n, _, _, _, _)) -> n = "main") funcs with
  | None -> error "Program has no main function"
  | Some (Ast.Func (loc, _, generic, t, params, _)) ->
      if generic <> None || params <> [] || t <> T_void then
        error ~loc "main must be declared as `func main() void`");
  (List.map (type_struct funcs structs) structs, List.map (type_func funcs structs) funcs)
