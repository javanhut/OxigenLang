def run(n):
    parts = ["alpha", "beta", "gamma", "delta", "epsilon", "zeta", "eta", "theta"]
    total = 0
    for _ in range(n):
        text = "::".join(parts)
        total += len(text)
    return total


print(run(1000000))
