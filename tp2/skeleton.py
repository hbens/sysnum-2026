from typing import Callable
from dataclasses import dataclass

import lib_carotte
from lib_carotte import Variable, VariableOrDefer, Reg, Not, Mux, Constant, Defer, Input

def reg_n(x: VariableOrDefer) -> Variable:
    """n-bit register"""
    if x.bus_size == 1:
        return Reg(x)
    return Reg(x[0]) + reg_n(x[1:])

def and_n(l: Variable, r: Variable) -> Variable:
    """n-bit and"""
    assert l.bus_size == r.bus_size
    if l.bus_size == 1:
        return l & r
    return (l[0] & r[0]) + and_n(l[1:], r[1:])

def or_n(l: Variable, r: Variable) -> Variable:
    """n-bit or"""
    assert l.bus_size == r.bus_size
    if l.bus_size == 1:
        return l | r
    return (l[0] | r[0]) + or_n(l[1:], r[1:])

def mux_n(c: Variable, f: Variable, t: Variable) -> Variable:
    """n-bit mux"""
    assert c.bus_size == 1
    assert f.bus_size == t.bus_size
    if f.bus_size == 1:
        return Mux(c, f, t)
    return Mux(c, f[0], t[0]) + mux_n(c, f[1:], t[1:])



@dataclass
class Assign:
    ident: str
    expr: "Expr"

@dataclass
class Nop:
    pass

@dataclass
class Pause:
    pass

@dataclass
class Seq:
    lhs: "Stmt"
    rhs: "Stmt"

@dataclass
class Branch:
    cond: "Expr"
    t: "Stmt"
    f: "Stmt"

@dataclass
class Loop:
    label: str
    body: "Stmt"

@dataclass
class Break:
    label: str

@dataclass
class Const:
    value: str

@dataclass
class Var:
    ident: str

# Expressions are functions of an environment
Expr = Callable[[dict[str, Variable]], Variable]
Stmt = Nop | Pause | Assign | Seq | Branch | Loop | Break



def free_variables(stmt: Stmt) -> set[str]:
    match stmt:
        case Nop():
            return set()
        case Pause():
            return set()
        case Assign(ident, _):
            return { ident }
        case Seq(lhs, rhs):
            return free_variables(lhs) | free_variables(rhs)
        case Branch(_, _, _):
            return set()
        case Loop(_, _):
            return set()
        case Break(_):
            return set()



def Await(expr: Expr):
    return Loop("await", Branch(expr, Break("await"), Nop()))



def main():
    a = Input(1)
    prog = Seq(Assign("b", lambda _: Constant("01000010")), Seq(Await(lambda _: a), Assign("b", lambda _: Constant("10101010"))))
