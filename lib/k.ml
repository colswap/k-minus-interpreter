(*
 * SNU 4190.310 Programming Languages 2025 Spring
 *  K-- Interpreter
 *)

(** Location Signature *)
module type LOC = sig
  type t

  val base : t
  val equal : t -> t -> bool
  val diff : t -> t -> int
  val increase : t -> int -> t
end

module Loc : LOC = struct
  type t = Location of int

  let base = Location 0
  let equal (Location a) (Location b) = a = b
  let diff (Location a) (Location b) = a - b
  let increase (Location base) n = Location (base + n)
end

(** Memory Signature *)
module type MEM = sig
  type 'a t

  exception Not_allocated
  exception Not_initialized

  val empty : 'a t
  val load : 'a t -> Loc.t -> 'a
  val store : 'a t -> Loc.t -> 'a -> 'a t
  val alloc : 'a t -> Loc.t * 'a t
end

module type ENV = sig
  type ('a, 'b) t

  exception Not_bound

  val empty : ('a, 'b) t
  val lookup : ('a, 'b) t -> 'a -> 'b
  val bind : ('a, 'b) t -> 'a -> 'b -> ('a, 'b) t
end

module Mem : MEM = struct
  exception Not_allocated
  exception Not_initialized

  type 'a content = V of 'a | U
  type 'a t = M of Loc.t * 'a content list

  let empty = M (Loc.base, [])

  let rec replace_nth l n c =
    match l with
    | h :: t -> if n = 1 then c :: t else h :: replace_nth t (n - 1) c
    | [] -> raise Not_allocated

  let load (M (boundary, storage)) loc =
    match List.nth storage (Loc.diff boundary loc - 1) with
    | V v -> v
    | U -> raise Not_initialized

  let store (M (boundary, storage)) loc content =
    M (boundary, replace_nth storage (Loc.diff boundary loc) (V content))

  let alloc (M (boundary, storage)) =
    (boundary, M (Loc.increase boundary 1, U :: storage))
end

module Env : ENV = struct
  exception Not_bound

  type ('a, 'b) t = E of ('a -> 'b)

  let empty = E (fun x -> raise Not_bound)
  let lookup (E env) id = env id
  let bind (E env) id loc = E (fun x -> if x = id then loc else env x)
end

module type KMINUS = sig
  exception Error of string

  type id = string

  type exp =
    | NUM of int | TRUE | FALSE | UNIT
    | VAR of id
    | ADD of exp * exp | SUB of exp * exp | MUL of exp * exp | DIV of exp * exp
    | EQUAL of exp * exp | LESS of exp * exp | NOT of exp
    | SEQ of exp * exp
    | IF of exp * exp * exp
    | WHILE of exp * exp
    | LETV of id * exp * exp
    | ASSIGN of id * exp
    | READ of id | WRITE of exp

  type program = exp
  type memory
  type env
  type value = Num of int | Bool of bool | Unit

  val emptyMemory : memory
  val emptyEnv : env
  val run : memory * env * program -> value
end

module K : KMINUS = struct
  exception Error of string

  type id = string

  type exp =
    | NUM of int | TRUE | FALSE | UNIT
    | VAR of id
    | ADD of exp * exp | SUB of exp * exp | MUL of exp * exp | DIV of exp * exp
    | EQUAL of exp * exp | LESS of exp * exp | NOT of exp
    | SEQ of exp * exp
    | IF of exp * exp * exp
    | WHILE of exp * exp
    | LETV of id * exp * exp
    | ASSIGN of id * exp
    | READ of id | WRITE of exp

  type program = exp
  type value = Num of int | Bool of bool | Unit
  type memory = value Mem.t

  type env = (id, env_entry) Env.t
  and env_entry = Loc.t

  let emptyMemory = Mem.empty
  let emptyEnv = Env.empty

  let value_int = function
    | Num n -> n
    | _ -> raise (Error "TypeError : not int")

  let value_bool = function
    | Bool b -> b
    | _ -> raise (Error "TypeError : not bool")

  let value_unit = function
    | Unit -> ()
    | _ -> raise (Error "TypeError : not unit")

  let lookup_env_loc env x =
    try Env.lookup env x with Env.Not_bound -> raise (Error "Unbound")

  let rec eval mem env exp =
    match exp with
    | NUM n -> (Num n, mem)
    | TRUE -> (Bool true, mem)
    | FALSE -> (Bool false, mem)
    | UNIT -> (Unit, mem)
    | VAR x ->
        let loc = lookup_env_loc env x in
        let v = Mem.load mem loc in
        (v, mem)
    | ADD (e1, e2) ->
        let v1, mem1 = eval mem env e1 in
        let v2, mem2 = eval mem1 env e2 in
          (match v1, v2 with
          | Num n1, Num n2 -> (Num (n1 + n2), mem2)
          | _ -> raise (Error "TypeError : ADD operands not int"))

    | SUB (e1, e2) ->
        let v1, mem1 = eval mem env e1 in
        let v2, mem2 = eval mem1 env e2 in
        (Num (value_int v1 - value_int v2), mem2)
    | MUL (e1, e2) ->
        let v1, mem1 = eval mem env e1 in
        let v2, mem2 = eval mem1 env e2 in
        (Num (value_int v1 * value_int v2), mem2)
    | DIV (e1, e2) ->
        let v1, mem1 = eval mem env e1 in
        let v2, mem2 = eval mem1 env e2 in
        let n2 = value_int v2 in
        if n2 = 0 then raise (Error "Division by zero")
        else (Num (value_int v1 / n2), mem2)
    | EQUAL (e1, e2) ->
        let v1, mem1 = eval mem env e1 in
        let v2, mem2 = eval mem1 env e2 in
        (match v1, v2 with
         | Num n1, Num n2 -> Bool (n1 = n2), mem2
         | Bool b1, Bool b2 -> Bool (b1 = b2), mem2
         | Unit, Unit -> Bool true, mem2
         | _ -> Bool false, mem2)
    | LESS (e1, e2) ->
        let v1, mem1 = eval mem env e1 in
        let v2, mem2 = eval mem1 env e2 in
        (Bool (value_int v1 < value_int v2), mem2)
    | NOT e ->
        let v, mem' = eval mem env e in
        (Bool (not (value_bool v)), mem')
    | SEQ (e1, e2) ->
        let _, mem1 = eval mem env e1 in
        eval mem1 env e2
    | IF (e1, e2, e3) ->
        let cond, mem1 = eval mem env e1 in
        if value_bool cond then eval mem1 env e2
        else eval mem1 env e3
    | WHILE (e1, e2) ->
        let rec loop mem =
          let v_cond, mem1 = eval mem env e1 in
          match v_cond with
          | Bool true -> 
            let _, mem2 = eval mem1 env e2 in 
            loop mem2
          | Bool false -> (Unit, mem1)
          | _ -> raise (Error "TypeError : WHILE condition not bool")
        in 
        loop mem
    | LETV (x, e1, e2) ->
        let v1, mem1 = eval mem env e1 in
        let l, mem2 = Mem.alloc mem1 in
        let mem3 = Mem.store mem2 l v1 in
        let env' = Env.bind env x l in
        eval mem3 env' e2
    | ASSIGN (x, e) ->
        let v1, mem1 = eval mem env e in
        let l = lookup_env_loc env x in
        (v1, Mem.store mem1 l v1)
    | READ x ->
        let v = Num (read_int ()) in
        let l = lookup_env_loc env x in
        (v, Mem.store mem l v)
    | WRITE e ->
        let v, mem' = eval mem env e in
        let n = value_int v in
        let _ = print_endline (string_of_int n) in
        (v, mem')

  let run (mem, env, pgm) =
    let v, _ = eval mem env pgm in
    v
end