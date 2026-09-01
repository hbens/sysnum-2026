(*
  Usage: dune exec ./netlist_measure.exe -- [NETLIST...]

  This program allows measuring the critical path and area of a netlist.
  The critical path is computed this way:
  - It is the path with highest cost from a register to another register.
  - Each path has a base cost of 10 (contributed by the start and end register).
  - NOT has a cost of 0, AND a cost of 2 and XOR a cost of 3.
  - All other primitives are treated as if implemented using these and registers.
  - Inputs (resp. outputs) are treated as register outputs (resp. inputs).
  - Constants do not contribute to the path.
  - Dead code is counted as an output.
*)

open Netlist_ast

type time = int

type area = {
  (* gate count *)
  gates: int;
  (* register count (bits) *)
  registers: int;
  (* memory amount (bits) *)
  memory: int;
}

(* delay of constants *)
let const_cost = Int.min_int
(* delay of AND, OR and variants with NOT on inputs *)
let and_cost = 2
let or_cost = and_cost
let nand_cost = and_cost
(* delay of XOR and XNOR *)
let xor_cost = 3
(* delay of REG *)
let reg_cost = 10
(* delay of inputs *)
let input_cost = reg_cost

let gate_cost (op: binop): time = match op with
  | And -> and_cost
  | Or -> or_cost
  | Xor -> xor_cost
  | Nand -> nand_cost

let width_ty (t: ty): int = match t with
  | TBit -> 1
  | TBitArray n -> n

let width_val (v: value): int = match v with
  | VBit _ -> 1
  | VBitArray arr -> Array.length arr

(* Timing of an [arg] *)
let arg_timing (timings: time list Env.t) (x: arg): time list = match x with
  | Aconst v -> List.init (width_val v) (fun _ -> const_cost)
  | Avar ident -> Env.find ident timings

(* Timing of a gate *)
let gate_timing (op: binop) (lhs: time) (rhs: time): time =
  gate_cost op + max lhs rhs

let and_timing = gate_timing And
let or_timing = gate_timing Or

let mux_timing c f t = and_timing c (and_timing f t)

(* Timing of an optimally synthesized AND tree *)
let rec and_tree_timing (inputs: time list): time = match List.sort Int.compare inputs with
  | [] -> const_cost
  | [a] -> a
  | a :: b :: q -> and_tree_timing (and_timing a b :: q)

(* Timing of a synthesized mux tree *)
(* Assumes all 2^n data arrive at the same time *)
(* Note: I have no proof this synthesizer is 100% optimal, but it is 100% good enough *)
let rec mux_tree_timing (data_timing: time) (addr_timings: time list): time =
  let addr_width = List.length addr_timings in
  (* Sort addr wires by timing without loss of generality *)
  let addr_timings = List.sort Int.compare addr_timings in
  (* A simpler mux tree synthesizer *)
  let simple_mux_tree_timing (data_timing: time) (addr_timings: time list): time =
    (* Mask data using an using an AND tree *)
    let mask_timing = and_tree_timing (data_timing :: addr_timings) in
    (* Merge masked datas using a complete OR tree *)
    mask_timing + (List.length addr_timings) * or_cost
  in
  let addr_prefixes = (List.init addr_width (fun k -> List.take (k+1) addr_timings)) in
  (* partial_timing[k] contains the timing for muxing with the first k addr bits *)
  let partial_timings = List.fold_left (fun partial_timings addr_prefix ->
    let (composite_timing, empty_list) = List.fold_left (fun (best_timing, addr_slice) partial_timing ->
      let candidate = simple_mux_tree_timing partial_timing addr_slice in
      let best_timing = min best_timing candidate in
      (best_timing, List.tl addr_slice)
    ) (Int.max_int, addr_prefix) partial_timings in
    assert (empty_list = []);
    partial_timings @ [composite_timing]
  ) [reg_cost] addr_prefixes in
  List.nth partial_timings addr_width

let critical_path (p: program): time =
  let timings = Env.empty in
  (* Inputs *)
  let timings =
    List.fold_left (fun timings ident ->
      let w = width_ty (Env.find ident p.p_vars) in
      Env.add ident (List.init w (fun _ -> input_cost)) timings
    ) timings p.p_inputs
  in
  (* Reg *)
  let timings =
    List.fold_left (fun timings (ident, def) -> match def with
      | Ereg _ ->
        let w = width_ty (Env.find ident p.p_vars) in
        Env.add ident (List.init w (fun _ -> reg_cost)) timings
      | _ -> timings
    ) timings p.p_eqs
  in
  (* Combinatorial *)
  let timings = List.fold_left (fun timings (ident, def) -> match def with
    | Earg arg | Enot arg -> Env.add ident (arg_timing timings arg) timings
    | Ereg _ -> timings
    | Ebinop (op, lhs, rhs) ->
      let lhs = arg_timing timings lhs in
      let rhs = arg_timing timings rhs in
      let timing = List.map2 (gate_timing op) lhs rhs in
      Env.add ident timing timings
    | Emux (c, f, t) ->
      let c = arg_timing timings c |> List.hd in
      let f = arg_timing timings f in
      let t = arg_timing timings t in
      let timing = List.map2 (mux_timing c) f t in
      Env.add ident timing timings
    | Erom (_, word_size, read_addr) | Eram (_, word_size, read_addr, _, _, _) ->
      let storage_timing = reg_cost in
      let addr_timings = arg_timing timings read_addr in
      let timing = mux_tree_timing storage_timing addr_timings in
      let timing = List.init word_size (fun _ -> timing) in
      Env.add ident timing timings
    | Econcat (lhs, rhs) ->
      let lhs = arg_timing timings lhs in
      let rhs = arg_timing timings rhs in
      let timing = lhs @ rhs in
      Env.add ident timing timings
    | Eslice (i1, i2, a) ->
      let a = arg_timing timings a in
      let timing = List.drop i1 (List.take (i2+1) a) in
      Env.add ident timing timings
    | Eselect (i, a) ->
      let a = arg_timing timings a in
      let timing = [List.nth a i] in
      Env.add ident timing timings
  ) timings p.p_eqs
  in
  let worst_path = List.fold_left (fun worst_path (ident, def) ->
    let worst_path = List.fold_left max worst_path (Env.find ident timings) in
    match def with
    | Eram (_, word_size, _, write_enable, write_addr, data) -> (
      (* Compute RAM write paths *)
      let write_addr = arg_timing timings write_addr in
      let write_enable = arg_timing timings write_enable in
      assert (List.length write_enable = 1);
      let write_enable = List.hd write_enable in
      let data = arg_timing timings data in
      let masked_timing = List.map (fun x -> and_tree_timing (x :: write_enable :: write_addr)) data in
      let storage_timing = (List.init word_size (fun _ -> reg_cost)) in
      let loopback_timing = List.map (and_timing write_enable) storage_timing in
      let write_paths = List.map2 or_timing masked_timing loopback_timing in
      List.fold_left max worst_path write_paths
    )
    | _ -> worst_path
  ) 0 p.p_eqs in
  worst_path

let area (p: program): area =
  List.fold_left (fun area (ident, def) -> match def with
    | Earg _ | Enot _ | Econcat _ | Eslice _ | Eselect _ -> area
    | Ereg _ -> { area with registers = area.registers + 1 }
    | Ebinop (op, _, _) -> { area with gates = area.gates + 1 }
    | Emux (c, f, t) -> { area with gates = area.gates + 3 }
    | Erom (addr_size, word_size, _) | Eram (addr_size, word_size, _, _, _, _) -> { area with memory = area.memory + (1 lsl addr_size) * word_size }
  ) { gates = 0; registers = 0; memory = 0 } p.p_eqs

let measure filename =
  let p =
    try Netlist.read_file filename
    with Netlist.Parse_error s ->
      Format.eprintf "An error accurred: %s@." s; exit 2
  in
  let p =
    try Scheduler.schedule p
    with Scheduler.Combinational_cycle ->
      Format.eprintf "The netlist has a combinatory cycle.@."; exit 1
  in
  let critical_path = critical_path p in
  let area = area p in
  Format.printf "Critical path: %d u, Gates: %d gates, Registers: %d bits, Memory: %d bits\n" critical_path area.gates area.registers area.memory

let main () =
  Arg.parse
    []
    measure
    ""
;;

main ()
