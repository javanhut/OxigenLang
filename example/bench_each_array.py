def run(n):
    items = []
    i = 0
    while i < n:
        items.append(i % 13)
        i += 1
    total = 0
    for _ in range(5):
        for x in items:
            total += x
    return total


print(run(1000000))
