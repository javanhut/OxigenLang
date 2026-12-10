def run(n):
    text = "alpha,beta,gamma,delta,epsilon,zeta,eta,theta"
    total = 0
    for _ in range(n):
        parts = text.split(",")
        total += len(parts) + len(parts[3])
    return total


print(run(500000))
