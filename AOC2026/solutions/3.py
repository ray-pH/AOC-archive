import itertools


def parse(exn: int = 0):
    path = "../inputs/3.txt" if exn == 0 else f"../inputs/3ex{exn}.txt"
    with open(path) as f:
        return f.read().strip().split('\n')

def tree_coords(map: list[str]) -> list[tuple[int,int]]:
    list = []
    for (j,row) in enumerate(map):
        for (i,c) in enumerate(row):
            if (c == '#'): list.append((i,j))
    return list

def count_square(map: list[str], coords: list[tuple[int,int]]) -> int:
    count = 0
    for (a,b) in itertools.combinations(coords, 2):
        if (b[1] != a[1]): continue
        s = b[0] - a[0]
        y = a[1] + s
        if (y >= len(map)): continue
        if (map[y][a[0]] == '#' and map[y][b[0]] == '#'): count += 1
    return count
    
def count_square_rotate(map: list[str], coords: list[tuple[int,int]]) -> int:
    count = 0
    for (a,b) in itertools.combinations(coords, 2):
        if (b[0] <= a[0]): continue
        delx = b[0] - a[0]
        dely = b[1] - a[1]
        cx = a[0] + dely
        cy = a[1] - delx
        dx = cx + delx
        dy = cy + dely
        if cx < 0 or cy < 0 or dx < 0 or dy < 0: continue
        try:
            if (map[dy][dx] == '#' and map[cy][cx] == '#'): 
                count += 1
                # print(count, a,b,(cx,cy),(dx,dy));
        except IndexError:
            pass
        finally:
            pass
    return count
    
def a(exn = 0):
    map = parse(exn)
    coords = tree_coords(map)
    count = count_square(map, coords)
    return count
    
def b(exn = 0):
    map = parse(exn)
    coords = tree_coords(map)
    count = count_square_rotate(map, coords)
    return count


import os; os.system("clear")
print(a())
print(b())
