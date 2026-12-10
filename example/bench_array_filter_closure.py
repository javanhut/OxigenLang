def run(n, cutoff):
    items = list(range(1024))

    def keep(x):
        return x > cutoff

    total = 0
    for _ in range(n):
        result = list(filter(keep, items))
        total += len(result) + result[10]
    return total


print(run(1000, 300))
