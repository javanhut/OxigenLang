def churn(n):
    m = {}
    i = 0
    while i < n:
        m[str(i)] = i
        i += 1
    i = 0
    while i < n:
        if i % 2 == 0:
            del m[str(i)]
        i += 1
    return len(m)


print(churn(1000000))
