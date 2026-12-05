from enum import Enum, auto

class Action(Enum):
    APPEND = auto()
    MUL    = auto()
    DIV    = auto()
    REPL   = auto()
    OCT    = auto()
    BKSP   = auto()

type Button = tuple[Action, int, int]

def apply_button(button: Button, n: int) -> int:
    match button:
        case (Action.APPEND, a, _): return n * 10 + a
        case (Action.MUL, a, _):    return n * a
        case (Action.DIV, a, _):    return n // a
        case (Action.REPL, a, b):   return int(str(n).replace(str(a), str(b)))
        case (Action.OCT, _, _):    return int(oct(n)[2:])
        case (Action.BKSP, _, _):   return n // 10

def action_parse(s: str) -> Button:
    if (s == "bksp"): return (Action.BKSP, 0, 0)
    if (s == "oct"): return (Action.OCT, 0, 0)
    if (s.startswith('*')): return (Action.MUL, int(s[1:]), 0)
    if (s.startswith('/')): return (Action.DIV, int(s[1:]), 0)
    if ('->' in s): 
        [a,b] = s.split('->')
        return (Action.REPL, int(a), int(b))
    return (Action.APPEND, int(s), 0)

def parse(exn: int = 0):
    path = "../inputs/5.txt" if exn == 0 else f"../inputs/5ex{exn}.txt"
    with open(path) as f:
        return [action_parse(s[1:-1]) for s in f.read().strip().split(' ')]

def try_all_buttons(number: int, buttons: list[Button]) -> set[int]:
    result: set[int] = set()
    for b in buttons:
        result.add(apply_button(b, number))
    return result

def try_all_buttons_set(numbers: set[int], buttons: list[Button]) -> set[int]:
    result: set[int] = set()
    for n in numbers:
        result.update(try_all_buttons(n, buttons))
    return result

def a(exn: int = 0):
    buttons = parse(exn)
    sets = [set([0])]
    for i in range(3):
        newset = try_all_buttons_set(sets[i], buttons)
        sets.append(newset)
    finalset: set[int] = set()
    for s in sets: finalset.update(s)
    return sum(finalset)

def b(exn: int = 0):
    buttons = parse(exn)
    reachable: set[int] = set()
    curr = set([0])
    while True:
        curr = {x for x in try_all_buttons_set(curr, buttons) if x <= 9999}
        curr.difference_update(reachable)
        reachable.update(curr)
        if (len(curr) == 0): break
    return sum(reachable)
    
print(a())
print(b())
