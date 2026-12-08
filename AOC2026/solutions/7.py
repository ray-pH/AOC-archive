from typing import Literal
import re
import networkx as nx
import matplotlib.pyplot as plt

type Rel = tuple[Literal["at"], int, int] | tuple[Literal["from"], str, int, int] | tuple[Literal["between"], str, str] | tuple[Literal["double"], str, str] | None

def parse_line(s: str) -> tuple[str, Rel]:
    # A is at 10606,13707
    m = re.search(r"([A-Z]+) is at (\d+),(\d+)", s)
    if m: return m.group(1), ("at", int(m.group(2)), int(m.group(3)))
    # B is +17,-161 from A
    m = re.search(r"([A-Z]+) is ([+-]?\d+),([+-]?\d+) from ([A-Z]+)", s)
    if m: return m.group(1), ("from", m.group(4), int(m.group(2)), int(m.group(3)))
    # D is between E and B
    m = re.search(r"([A-Z]+) is between ([A-Z]+) and ([A-Z]+)", s)
    if m: return m.group(1), ("between", m.group(2), m.group(3))
    # invalid
    return "", None


def parse(exn: int = 0) -> dict[str, Rel]:
    path = "../inputs/7.txt" if exn == 0 else f"../inputs/7ex{exn}.txt"
    with open(path) as f:
        lines =  f.read().strip().split('\n')
        return dict(map(parse_line, lines))

def solve_a(target: str, rels: dict[str, Rel], known: dict[str, tuple[int, int]]) -> tuple[int, int]:
    rel = rels[target]
    match rel:
        case "at", x, y:
            known[target] = (x,y)
        case "from", a, dx, dy:
            (ax, ay) = solve_a(a, rels, known)
            known[target] = (ax + dx, ay + dy)
        case "between", a, b:
            (ax, ay) = solve_a(a, rels, known)
            (bx, by) = solve_a(b, rels, known)
            known[target] = ((ax + bx)//2, (ay + by)//2)
        case "double", _, _: pass
        case None: pass
    # print(target, known[target])
    return known[target]

def add_to_rrel(rrel: dict[str, list[Rel]], s: str, rel: Rel):
    if s not in rrel: rrel[s] = []
    rrel[s].append(rel)

def generate_rrel(rels: dict[str, Rel]) -> tuple[dict[str, list[Rel]], dict[str, tuple[int,int]]]:
    rrel: dict[str, list[Rel]] = {}
    known: dict[str, tuple[int, int]] = {}
    for s, rel in rels.items():
        match rel:
            case "at", x, y:
                known[s] = (x,y)
            case "from", a, dx, dy:
                add_to_rrel(rrel, s, ("from", a, dx, dy))
                add_to_rrel(rrel, a, ("from", s, -dx, -dy))
            case "between", a, b:
                add_to_rrel(rrel, s, ("between", a, b))
                add_to_rrel(rrel, a, ("double", b, s))
                add_to_rrel(rrel, b, ("double", a, s))
            case "double", _, _: pass
            case None: pass
    return rrel, known

def rel_dep(rel: Rel) -> list[str]:
    match rel:
        case "from", a, _, _: return [a]
        case "between", a, b: return [a,b]
        case "double", a, m : return [a,m]
        case "at", _, _ : return []
        case None: return []

# def all_dep_known(rel: Rel, known: dict[str, tuple[int, int]]) -> bool:
    # deps = rel_dep(rel)
    # return all([d in known ])
    # for d in deps: 
        # if d not in known: return False
    # return True

def get_pos_known(target: str, rel: Rel, known: dict[str, tuple[int, int]]) -> tuple[int, int]:
    # assume dep already known
    match rel:
        case "from", a, dx, dy:
            (ax, ay) = known[a]
            known[target] = (ax + dx, ay + dy)
        case "between", a, b:
            (ax, ay) = known[a] 
            (bx, by) = known[b]
            known[target] = ((ax + bx)//2, (ay + by)//2)
        case "double", a, m:
            (ax, ay) = known[a]
            (mx, my) = known[m]
            dx = mx - ax
            dy = my - ay
            known[target] = (mx + dx, my + dy)
        case "at", x, y: 
            known[target] = (x,y)
        case None: pass
    return known[target]

def solve_b(target: str, rrel: dict[str, list[Rel]], known: dict[str, tuple[int, int]]) -> tuple[int, int]:
    prev_len = 0
    while target not in known:
        print(len(known))
        curr_len = len(known)
        if (prev_len == curr_len): break
        prev_len = curr_len
        # not_known = set(rrel.keys()).difference(known.keys())
        # print(not_known)
        toremove: list[str] = []
        for s, rels in rrel.items():
            for rel in rels:
                deps = rel_dep(rel)
                is_all_dep_known = all((d in known) for d in deps)
                if (is_all_dep_known):
                    _ = get_pos_known(s, rel, known)
                    toremove.append(s)
                    break
        # for s in toremove:
            # _ = rrel.pop(s)
    return known[target]

def a(exn: int = 0):
    rels = parse(exn)
    (x,y) = solve_a("SHOVEL", rels, {})
    return f"{x},{y}"

def b(exn: int = 0):
    rels = parse(exn)
    rrel, known = generate_rrel(rels)
    (x,y) = solve_b("X", rrel, known)
    return f"{x},{y}"

# print(a())
print(b())
