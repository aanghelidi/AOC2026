import sympy as sp

with open("input.txt") as f:
    lines = [line.split() for line in f.readlines()]

symbols = {}


def variable(name: str) -> sp.Symbol:
    if name not in symbols:
        symbols[name] = sp.symbols(f"{name}_x {name}_y")
    return symbols[name]


def parse_coordinate(text: str) -> tuple[int, int]:
    x, y = text.split(",")
    return int(x), int(y)


equations = []
for line in lines:
    match line:
        case [name, "is", "at", location]:
            (nx, ny), (x, y) = variable(name), parse_coordinate(location)
            equations.extend([sp.Eq(nx, x), sp.Eq(ny, y)])

        case [name, "is", "between", a, "and", b]:
            (nx, ny), (ax, ay), (bx, by) = variable(name), variable(a), variable(b)
            equations.extend([sp.Eq(2 * nx, ax + bx), sp.Eq(2 * ny, ay + by)])

        case [name, "is", offset, "from", other]:
            (nx, ny), (ox, oy), (dx, dy) = (
                variable(name),
                variable(other),
                parse_coordinate(offset),
            )
            equations.extend([sp.Eq(nx, ox + dx), sp.Eq(ny, oy + dy)])

        case _:
            raise ValueError("Error while parsing line")

unknowns = [p for s in symbols.values() for p in s]
solutions = sp.linsolve(equations, unknowns)
values = dict(zip(unknowns, list(solutions)[0]))
x, y = (values[s] for s in symbols["X"])
print(f"Part 2: {x},{y}")
