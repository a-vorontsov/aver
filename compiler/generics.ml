open Types
open Ast

(* Substituting a type argument into generic struct and function
   definitions. (Checking that the type parameter is only used inside generic
   definitions happens in Typing.check_type.) *)

let rec instantiate_maybe_generic_struct_def maybe_type_param
    (Struct (loc, struct_name, maybe_generic, struct_fields) as struct_def) =
  match (maybe_generic, maybe_type_param) with
  | None, None -> Ok struct_def
  | None, Some type_param ->
      Error
        (Printf.sprintf
           "non-generic struct, %s, is being instantiated with type parameter, \
            %s"
           struct_name
           (type_to_string type_param))
  | Some Generic, None ->
      Error
        (Printf.sprintf
           "generic struct, %s, needs to be instantiated with a type parameter"
           struct_name)
  | Some Generic, Some type_param ->
      Ok
        (Struct
           ( loc,
             struct_name,
             maybe_generic,
             instantiate_maybe_generic_struct_fields type_param struct_fields ))

and instantiate_maybe_generic_struct_fields type_param struct_fields =
  List.map (instantiate_maybe_generic_struct_field type_param) struct_fields

and instantiate_maybe_generic_struct_field type_param
    (StructField (loc, field_name, type_expr)) =
  StructField
    (loc, field_name, instantiate_maybe_generic_type type_param type_expr)

and instantiate_maybe_generic_function_def maybe_type_param
    (Func (loc, func_name, maybe_generic, type_sig, params, block) as func_def)
    =
  match (maybe_generic, maybe_type_param) with
  | None, None -> Ok func_def
  | None, Some type_param ->
      Error
        (Printf.sprintf
           "non-generic function, %s, is being instantiated with type \
            parameter, %s"
           func_name
           (type_to_string type_param))
  | Some Generic, None ->
      Error
        (Printf.sprintf
           "generic function, %s, needs to be instantiated with a type \
            parameter"
           func_name)
  | Some Generic, Some type_param ->
      Ok
        (Func
           ( loc,
             func_name,
             maybe_generic,
             instantiate_maybe_generic_type type_param type_sig,
             instantiate_maybe_generic_function_params type_param params,
             block ))

and instantiate_maybe_generic_function_params type_param params =
  List.map (instantiate_maybe_generic_function_param type_param) params

and instantiate_maybe_generic_function_param type_param
    (loc, param_name, type_expr) =
  (loc, param_name, instantiate_maybe_generic_type type_param type_expr)

and instantiate_maybe_generic_type type_param type_expr =
  match type_expr with
  | T_generic -> type_param
  | T_obj (struct_name, maybe_param_type) ->
      let updated_param =
        match maybe_param_type with
        | Some maybe_in_generic_struct_param_type ->
            Some
              (instantiate_maybe_generic_type type_param
                 maybe_in_generic_struct_param_type)
        | None -> None
      in
      T_obj (struct_name, updated_param)
  | T_array t -> T_array (instantiate_maybe_generic_type type_param t)
  | _ -> type_expr
