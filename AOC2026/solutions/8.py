import math

# Seed: abcde
# Password start: 60
# Password length: 8

def parse(exn: int = 0):
    path = "../inputs/8.txt" if exn == 0 else f"../inputs/8ex{exn}.txt"
    with open(path) as f:
        lines = f.read().strip().split('\n')
        seed = lines[0].split(': ')[1]
        start = int(lines[1].split(': ')[1])
        length = int(lines[2].split(': ')[1])
        return seed, start, length

def step(s: str, n: int) -> str:
    return s + s[n-1:n-1+n][::-1]

def triangle_pair(n: int) -> tuple[int,int]:
    base = math.ceil((-1 + math.sqrt(1 + 8*n))/2)
    index = n - base*(base - 1)//2
    return base, index

def a(exn: int = 0):
    s, start, length = parse(exn)
    i = 1
    while len(s) < start + length:
        s = step(s,i)
        i += 1
    return s[start-1:start+length-1]

def b(exn: int = 0):
    s, start, length = parse(exn)
    start += 100000000000000
    l0 = len(s)
    # c = l0 + n/2(n+1)

    def normalize_pair(pair: tuple[int,int])-> tuple[int, int]:
        # print("n", pair)
        base, index = pair
        if base == 0:
            if index > l0: return normalize_pair((base + 1, index - l0))
            else: return pair
        if base < index: 
            np = (-1-2*base + math.sqrt((1+2*base)**2 - 4*(2*base - 2*index))) / 2
            n = math.ceil(np)
            return normalize_pair((base + n, index - n*base - n*(n-1)//2))
        if index <= 0: return normalize_pair((base - 1, index + base - 1))
        return pair


    def get_char(pair: tuple[int,int]) -> str:
        # print(pair, '-', end=" ")
        base, index = pair
        if base == 0: return s[index-1]
        base_tail_pair = normalize_pair((0, base))
        step = base - index
        pair = normalize_pair((base_tail_pair[0], base_tail_pair[1] + step))
        return get_char(pair)

    res = ""
    for i in range(length):
        x = start + i
        n = math.ceil((-1 + math.sqrt(1 + 8*(x - l0)))/2)
        x_end = l0 + (n * (n + 1)) // 2
        n_tail_pair = triangle_pair(n - l0)
        step = x_end - x
        pair = normalize_pair((n_tail_pair[0], n_tail_pair[1] + step))
        ch = get_char(pair)
        # print()
        # print(ch)
        res += ch

    return res

print(a())
print(b())
