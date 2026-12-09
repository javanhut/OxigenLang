def build(n):
    words = []
    i = 0
    while i < n:
        words.append(str(i))
        i += 1
    total = 0
    for w in words:
        total += len(w)
    return total


print(build(1000000))
