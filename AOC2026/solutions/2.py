def parse(exn: int = 0):
    path = "../inputs/2.txt" if exn == 0 else f"../inputs/2ex{exn}.txt"
    with open(path) as f:
        return f.read().split('\n')[0]

strip = "roygbv"
striplen = len(strip)
stripmap = {c:n for (n,c) in list(enumerate(strip))}
print(stripmap)

def a(exn = 0):
    program = parse(exn)
    pos = 0
    for c in program:
        step = ((stripmap[c] - (pos % striplen)) - 1) % striplen + 1
        pos += step
    return pos

def b(exn = 0):
    program = parse(exn)
    freq = {c:0 for c in strip}
    for c in program: freq[c] += 1
    newprogram = ''.join([c * freq[c] for c in "rvbgyo"])
    pos = 0
    for c in newprogram:
        step = ((stripmap[c] - (pos % striplen)) - 1) % striplen + 1
        pos += step
    return pos

print(a())
print(b())
