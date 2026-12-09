class Point:
    __slots__ = ("x", "y")

    def __init__(self, x, y):
        self.x = x
        self.y = y


class Circle:
    __slots__ = ("r",)

    def __init__(self, r):
        self.r = r


def build(n):
    points = []
    shapes = []
    i = 0
    while i < n:
        points.append(Point(i, i * 2))
        shapes.append(Circle(i))
        i += 1
    return len(points) + len(shapes)


print(build(1000000))
