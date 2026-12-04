def parse(exn: int = 0):
    path = "../inputs/4.txt" if exn == 0 else f"../inputs/4ex{exn}.txt"
    with open(path) as f:
        return f.read().strip().split('\n')

# rgbrgbrgbr
# ?rv
# o??v???y
# ??bg?v??
# ??b?????
# ???

def get_min_length(code: str) -> int:
    for strip_len in range(1,len(code)):
        invalid = False
        test_strip = '?' * strip_len
        for i in range(0, len(code), strip_len):
            curr_strip = code[i:i+strip_len]
            for n,(a,b) in enumerate(zip(test_strip, curr_strip)):
                if a == '?': 
                    test_strip = test_strip[:n] + b + test_strip[n+1:]
                    continue
                if b == '?': 
                    continue
                if a != b: 
                    invalid = True
                    break
            if invalid:
                break
        if not invalid:
            return strip_len
    return len(code)


def a(exn: int = 0):
    codes = parse(exn)
    lens = map(get_min_length, codes)
    return sum(lens)
    
def b(exn: int = 0):
    codes = parse(exn)
    code = "".join(codes)
    return get_min_length(code)


print(a())
print(b())
