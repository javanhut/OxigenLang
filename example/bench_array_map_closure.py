def run(n, scale):
    items = list(range(1024))

    def transform(x):
        return x * scale + 1

    total = 0
    for _ in range(n):
        result = list(map(transform, items))
        total += len(result) + result[500]
    return total


print(run(1000, 3))
