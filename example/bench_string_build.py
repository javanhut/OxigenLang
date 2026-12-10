def run(n):
    total = 0
    for _ in range(n):
        s = ""
        for _ in range(64):
            s = s + "abc123"
        total += len(s)
    return total


print(run(30000))
