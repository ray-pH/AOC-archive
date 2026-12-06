import math
import numpy as np

type Connection = tuple[int, set[int]]
type ConnectionMap = dict[int, set[int]]
type Grid = list[list[int]]

def parse_connection(s: str) -> Connection:
    [a,bs] = s.split('-')
    cs = bs.split(',')
    return(int(a), set(map(int, cs)))

def parse(exn: int = 0) -> ConnectionMap:
    path = "../inputs/6.txt" if exn == 0 else f"../inputs/6ex{exn}.txt"
    with open(path) as f:
        lines = f.read().strip().split('\n')
        return dict(map(parse_connection, lines))

def complete_connections(m: ConnectionMap) -> ConnectionMap:
    res = m.copy()
    for a, bs in m.items():
        for b in bs:
            if b in res:
                res[b].add(a)
            else:
                res[b] = set([a])
    return res

def grid_to_dict(grid: list[list[int]]) -> dict[int, tuple[int,int]]:
    d: dict[int, tuple[int,int]] = {}
    for i, row in enumerate(grid):
        for j, v in enumerate(row):
            d[v] = (i,j)
    return d

def build_grid(m: ConnectionMap) -> list[list[int]]:
    size = int(math.sqrt(len(m)))
    grid = [[0] * size for _ in range(size)]
    corners = [k for (k,v) in m.items() if len(v) == 2]
    grid[0][0] = corners[0]
    # top-left layer
    [bright, bbot] = m[grid[0][0]]
    grid[0][1] = bright
    grid[1][0] = bbot
    putset = set([grid[0][0], grid[0][1], grid[1][0]])
    for x in range(1,size-1):
        bs = m[grid[0][x]]
        bsides = [b for b in bs if len(m[b]) <= 3 and b not in putset]
        grid[0][x+1] = bsides[0]
        putset.add(bsides[0])
    for y in range(1,size-1):
        bs = m[grid[y][0]]
        bsides = [b for b in bs if len(m[b]) <= 3 and b not in putset]
        grid[y+1][0] = bsides[0]
        putset.add(bsides[0])
    # all subsequent layers
    for y in range(1,size):
        for x in range(1,size):
            aleft = grid[y][x-1]
            atop = grid[y-1][x]
            blefts = m[aleft]
            btop = m[atop]
            b = list(blefts.intersection(btop).difference(putset))[0]
            grid[y][x] = b
            putset.add(b)
    return grid


def a(exn: int = 0):
    connections = parse(exn)
    connections = complete_connections(connections)
    grid = build_grid(connections)
    size = len(grid)
    center = grid[size//2][size//2]
    return center

def b(exn: int = 0):
    connections = parse(exn)
    connections = complete_connections(connections)
    grid = build_grid(connections)
    dic = grid_to_dict(grid)
    p1 = dic[1]
    p2 = dic[2]
    p3 = dic[3]
    pz = dic[2026]

    p1a = (47,30)
    p2a = (29,59)
    p3a = (56,35)
    # pza ?

    q2 = (p2[0] - p1[0], p2[1] - p1[1])
    q3 = (p3[0] - p1[0], p3[1] - p1[1])
    qz = (pz[0] - p1[0], pz[1] - p1[1])

    # qz = m q2 + n q3

    # qzx = m q2x + n q3x
    # qzy = m q2y + n q3y

    m: float
    n: float
    m, n = np.linalg.solve(
        [[q2[0], q3[0]], [q2[1], q3[1]]],
        [qz[0], qz[1]]
    )

    q2a = (p2a[0] - p1a[0], p2a[1] - p1a[1])
    q3a = (p3a[0] - p1a[0], p3a[1] - p1a[1])
    # qza = m q2a + n q3a
    qzax = m * q2a[0] + n * q3a[0]
    qzay = m * q2a[1] + n * q3a[1]

    pzax = qzax + p1a[0]
    pzay = qzay + p1a[1]

    return f"{int(pzax)},{int(pzay)}"

    
print(a())
print(b())
