def walk(depth, seed):
    pair = [seed + 1, seed + 2]
    if depth == 0:
        return pair[0] + pair[1]
    return walk(depth - 1, pair[0]) + walk(depth - 1, pair[1])


print(walk(18, 0))
