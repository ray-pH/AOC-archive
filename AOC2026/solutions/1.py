def parse(ex: bool = False):
    path = "../inputs/1ex.txt" if ex else "../inputs/1.txt"
    with open(path) as f:
        lines = f.read().split('\n')
        num = [int(l) for l in lines if l]
        return num

def countfreq(arr):
    freq = {}
    for a in arr:
        if a in freq:
            freq[a] += 1
        else:
            freq[a] = 0
    return freq


def a():
    num = parse()
    freq = countfreq(num)
    ft = list(freq.items())
    ft.sort(key=lambda x: x[1], reverse=True)
    res = ft[0][0] * ft[1][0] * ft[2][0]
    print(res)

def b():
    num = parse()
    freq = countfreq(num)
    ft = list(freq.items())
    ft.sort(key=lambda x: x[1])
    res = ft[0][0] * ft[1][0] * ft[2][0]
    print(res)

a()
b()
