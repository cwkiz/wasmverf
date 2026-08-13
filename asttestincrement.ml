type value_type = I32 | I64 | F32 | F64 | Func_ref | Extern_ref
type value =
  | VI32 of int32 | VI64 of int64 | VF32 of float | VF64 of float
  | VFunc_ref of int option | VExtern_ref of int option

type func_type = { params : value_type array; results : value_type array }
type limits = { min : int; max : int option }
type memory_type = { limits : limits; shared : bool; memory64 : bool }
type table_type = { element : value_type; limits : limits }
type global_type = { value : value_type; mutable_ : bool }

let equal_value_type a b = a = b
let string_of_value_type = function
  | I32 -> "i32" | I64 -> "i64" | F32 -> "f32" | F64 -> "f64"
  | Func_ref -> "funcref" | Extern_ref -> "externref"
let type_of_value = function
  | VI32 _ -> I32 | VI64 _ -> I64 | VF32 _ -> F32 | VF64 _ -> F64
  | VFunc_ref _ -> Func_ref | VExtern_ref _ -> Extern_ref


type binop = I32_add | I32_sub | I32_mul | I32_div_s | I64_add | I64_sub | I64_mul
type unop = I32_eqz | I64_eqz
type control = Block_type of value_type array | Loop_type of value_type array | If_type of value_type array
type instr =
  | Nop | Unreachable | Drop | Select
  | Const of value | Local_get of int | Local_set of int | Local_tee of int
  | Global_get of int | Global_set of int
  | Binop of binop | Unop of unop
  | Call of int | Return | Br of int | Br_if of int
  | Block of control * instr list | Br_table of int list * int
  | Load_i32 of { align : int; offset : int } | Store_i32 of { align : int; offset : int }

type func = { type_index : int; locals : value_type array; body : instr list }
type import_desc = Import_func of int | Import_memory of memory_type
type import = { module_name : string; name : string; desc : import_desc }
type export_desc = Export_func of int | Export_memory of int
type export = { export_name : string; desc : export_desc }
type module_ = {
  types : func_type array; imports : import array; funcs : func array;
  memories : memory_type array; exports : export array; start : int option;
}
let empty = { types=[||]; imports=[||]; funcs=[||]; memories=[||]; exports=[||]; start=None }
type control_frame = {
  kind : [ `Block | `Loop | `If | `Function ];
  height : int;
  params : value_type array;
  results : value_type array;
  label_types : value_type array;
  mutable unreachable : bool;
}

(* func (x:i32) -> i32{ return x+1 module sample*)
let modxpone =
  {
    type_index = 0;
    locals = [||];
    body = [
      Local_get 0;
      Const (VI32 1l);
      Binop I32_add;
    ];
  }
let sample_module = { 
  types = [| { params = [| I32 |]; results = [| I32 |]; } |]; 
  imports = [||]; 
  funcs = [| modxpone |]; 
  memories = [||];        
  exports = [||];       
  start = None;        
}
