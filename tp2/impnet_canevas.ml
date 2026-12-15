(* Imp-on-steroids : implementing a simple imperative program into *)
(* synchronous circuits *)

(* The following exercice can be implemented with Carotte.py:
 *- https://github.com/CarottePy/carotte.py
 *- by overloading every programming contruct of Imp
 *- this approach was popularized by Lava "Lava: Harware Design in Haskell",
 *- Mary Sheeran et al., ICFP'98)
*)

(* Imp: a small imperative language *)

type ident = int

module EnvNames = Map.Make (struct type t = ident let compare = compare end)
module SNames = Set.Make (struct type t = ident let compare = compare end)

(* Program, expression, instruction from Imp *)
type program =
  { inputs: ident list; (* inputs *)
    outputs: ident list; (* outputs *)
    locals: ident list; (* locals *)
    body: inst; (* body *)
  }

and inst =
  | Iassign of ident * exp (* [x := e] *)
  | Iseq of inst * inst (* [i1; i2] *)
  | Iif of exp * inst * inst (* [if e then i1 else i2] *)
  | Iloop of inst (* [loop i] *)
  | Itrap of ident * inst (* [trap id in i] *)
  | Iexit of ident (* [exit id] *)
  | Ivoid (* do nothing *)

and exp =
  | Eunop of unop * exp (* unop(e) *)
  | Ebinop of binop * exp * exp (* binop(e1, e2) *)
  | Emux of exp * exp * exp (* mux(e1, e2, e3) *)
  | Econst of const (* c *)
  | Evar of ident (* id *)

and unop =
  | Unot

and binop =
  | Uor | Uand | Uadd | Uminus

and const =
  | Cint of int 

(* free variables *)
let rec program_f { inputs; outputs; locals } =
  let set l =
    List.fold_left (fun acc x -> SNames.add x acc) SNames.empty l in
  set inputs, set outputs, set locals

(* Synchronous circuit = netlist *)
type wire = int (* the name of a wire *)

module Env = Map.Make (struct type t = wire let compare = compare end)
module S = Set.Make (struct type t = wire let compare = compare end)

(* an equation [x = net] in [eqs] means [for all n in Nat. x(n) = net(n)] *)
(* an equation [x = net] in [next] means [for all n in Nat. x(n+1) = net(n)] *)

type netlist =
  { inputs: S.t; (* input wires *)
    outputs: S.t; (* output wires *)
    locals: S.t; (* local wires *)
    eqs: net Env.t; (* equations *)
    next: net Env.t; (* next equations *)
  }

and net =
  | Nvar of wire
  | Nconst of const
  | Nunop of unop * net
  | Nbinop of binop * net * net
  | Nmux of net * net * net
  | Nreg of value option * net (* register initialized or not *)

and value = const

(* In the following, we suppose that programs are "well typed". This *)
(* should deserve being defined precisely, for ex., a boolean operation *)
(* should apply to boolean inputs *)
(* At this point, we consider that the compilation may fail if the program *)
(* is wrongly typed; or the result computed by the netlist is wrong *)

(* Questions *)

(*- principle: the computational part of the program is encoded by a netlist;
 *- the pc (program counter) is encoded with a one-hot representation *)

(* Q0: define a function which create an empty netlist, that is, *)
(* with no input, no output, no equations *)

let empty_netlist =
  { inputs = S.empty; outputs = S.empty;
    locals = S.empty; eqs = Env.empty; next = Env.empty }

let todo() = assert false

(* we suppose the existence of a function to generate fresh wire names *)
let index = ref 0
let reset () = index := 0
let fresh () = let v = !index in index := !index + 1; v

let mux net1 net2 net3 = Nmux(net1, net2, net3)
let reg net = Nreg(None, net)
let reg0 net = Nreg(Some(Cint(0)), net)
let var wire = Nvar(wire)
let true_t = Nconst(Cint(1))
let false_t = Nconst(Cint(0))

let not_t net = Nunop(Unot, net)
let and_t net1 net2 = Nbinop(Uand, net1, net2)
let or_t net1 net2 = Nbinop(Uor, net1, net2)
  
let unop netlist uop net =
  Nunop(uop, net), netlist
let binop netlist uop net =
  Nunop(uop, net), netlist

(* we define a context as a net-list and mapping between variables *)
(* in the Imp source and their corresponding wire in the netlist *)

type context =
  { mapping: wire Env.t; (* associate a wire to a variable in Imp *)
    netlist : netlist
  }

let find x { mapping } = Env.find x mapping

(* Q1: write the following three functions:
 *- [val input: context -> ident -> wire * context]
 *- [val output: context -> ident -> wire * context]
 *- [val local: context -> ident -> wire * context]
 *-
 *- which respectively add an input, output, local wire to context.netlist *)

(* add an input *)
let input { netlist = ({ inputs } as netlist); mapping } x = todo ()

(* add an output *)
let output { netlist = ({ outputs } as netlist); mapping } x = todo ()

(* add a local *)
let local { netlist = ({ locals } as netlist); mapping } x = todo ()

(* add a local wire *)
let local_wire { netlist = ({ locals } as netlist); mapping } = todo ()

(* Q2-1: add an equation *)
(* given a context [c], a wire name [wire] and a [net] *)
(* add the equation [wire = net] in [c.netlist] *)
(* it is supposed that there is not definition for [wire] in [c.netlist] *)
let add ({ netlist = { eqs } as netlist } as context) wire net = todo ()

(* Q2-2: update an equation for a memory; when [enable] is true *)
(* [wire = if enable then net else reg(wire)] or *)
(* [wire = if enable then net else old_net] *)
(* if no equation for wire is present, add *)
(* [wire = mux(enable, net, reg(wire))] *)
let update_memory ({ netlist = { next } as netlist } as context) enable wire net =
  todo ()

(* Q3: translate a variable [x] in Imp *)
let var_t ({ mapping } as context) x =
  todo ()

(* Q3: constant *)
let const_t context v = todo ()

(* Q4: translate unary, binary, ternary operators *)
let unop_t context uop net = todo ()
                     
let binop_t context bop net1 net2 = todo ()

let mux_t context net1 net2 net3 = todo ()

(* The purpose is to define a collection of *)
(* translation function [exp_t], [inst_t], etc. *)
(* which translate expressions, instructions, etc. *)

(* Q5: translation of expressions *)
(* compose the previous function in order to define a function:
 *- [val exp_t : context -> exp -> net * context] *)
let rec exp context e = todo ()

(* tranlation of instructions *)
(* Q6: translate the assignment [x := e] *)
let assign_t context go_in wire e_net = todo ()

let void_t context = todo ()

(* Q7: translate a sequence *)
(* one single assignment is done per clock cycle here *)
let seq_t (context:context) go_in f1 f2 = todo ()

(* Q8: translate a conditional: [if e then i1 else i2] *)
let cond_t context go_in e_net f_true f_false = todo ()

(* Q9: translate a loop. *)
(* [loop i] should behave as [i; loop i] *)
let loop_t context go_in f = todo ()

(* Q10: translate an exit id *)
let exit_t context go_in id = todo ()

(* Q11: translate a trap id in i *)
let trap_t context id go_in f = todo ()

(* Q12: translation of instructions *)
let rec inst i context go_in = todo ()

(* Q13: define a circuit which computes the boolean sequence *)
(* go = 1(0) *)
let go (context: context) = todo ()

(* Using a monadic style. The circuit is implicit, passed-in and out by *)
(* every function. This way, we can use a do-style notation which is written *)
type ('a, 's) state1 = { state: 's -> ('a * 's) }

let return x = { state = (fun s -> (x, s)) }
let (let*) m f =
  { state = fun s -> let (x, s') = m.state s in
                     (f x).state s' }
let run m x = fst (m.state x)

(* or even shorter *)
type ('a, 's) state = 's -> ('a * 's)

let return x = fun s -> (x, s)
let (let*) m f =
  fun s -> let (x, s') = m s in
                     f x s'
let run m x = fst (m x)

(* with a (let* ) form in OCaml.
   *- let* wire1 = local () in
   *- let* net1 = reg wire1 in
   *- let* net2 = or wire1 wire3 in
   *- return (net1, net2)
*)

(* Q13: rewrite functions using a state monad, that is *)
(* where the context is left implicit *)


(* All in all, this purely functional manner is a bit heavy. *)
(* It is possible to *)
(* make the circuit implicit and write simply *)
let global_netlist = ref empty_netlist

(* Now all functions a extremely simple since no explicit *)
(* pass-in and pass-out of the netlist is needed *)
(* E.g., a value can be a list of wires *)

