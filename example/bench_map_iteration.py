def run(n):
    items = {str(i): i for i in range(2048)}
    total = 0
    for _ in range(n):
        for key, value in items.items():
            total += len(key) + value
    return total


print(run(500))
