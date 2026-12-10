def run(n):
    items = [(i * 7919) % 4099 for i in range(4096)]
    total = 0
    for _ in range(n):
        result = sorted(items)
        total += result[1] + result[2048] + result[4095]
    return total


print(run(1000))
