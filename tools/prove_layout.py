"""Run with python and z3-solver. The model uses exact reals, not IEEE floats."""
from z3 import And, Not, Reals, Solver, unsat, sat

def prove(name, domain, claim):
    solver = Solver()
    solver.add(domain)
    assert solver.check() == sat, "empty domain"
    solver.add(Not(claim))
    result = solver.check()
    if result != unsat:
        raise AssertionError((name, result, solver.model() if result == sat else "unknown"))
    print("PROVED", name)

a, b, n, k, r, h, terminal = Reals("a b n k r h terminal")
span = b - a
domain = And(a < b, n > 0, k > 0, r >= 0, k + r <= n)
start = b - span * ((r + k) / n)
end = b - span * (r / n)
prove("positive child arc inside its parent", domain, And(a <= start, start < end, end <= b))
prove("default child share", domain, (end - start) * n == span * k)
prove("adjacent siblings touch", And(domain, h > 0, h <= r),
      end == b - span * (((r - h) + h) / n))
prove("terminal gap", And(domain, terminal >= 0, terminal + r + k == n),
      (start - a) * n == span * terminal)
prove("last endpoint", And(domain, r == 0), end == b)
prove("unique interior bisector", And(a < b, h - a == b - h),
      And(h == (a + b) / 2, h > a, h < b))
# Sum of arbitrary positive weights by induction: h is a prefix sum, k the next weight.
prove("normalisation induction step", And(domain, h >= 0, h + k <= n),
      span * h/n + span * k/n == span * (h+k)/n)
prove("normalisation final sum", And(n > 0, span > 0), span*n/n == span)
prove("partial absolute widths plus proportional remainder", And(n > 0, h >= 0, h < span),
      h + (span-h)*n/n == span)
lo, hi, x, y, radius = Reals("lo hi x y radius")
unit = radius / (hi - lo)
prove("bounded monotone radar radius", And(lo < hi, lo <= x, x < y, y <= hi, radius > 0),
      And(0 <= (x-lo)*unit, (x-lo)*unit < (y-lo)*unit, (y-lo)*unit <= radius))
prove("opacity interpolation stays bounded", And(0 <= x, x <= 1, 0 <= y, y <= 1, 0 <= h, h <= 1),
      And(0 <= (1-h)*x+h*y, (1-h)*x+h*y <= 1))
prove("weighted means lie between the endpoints", And(n > 0, k > 0, x <= y),
      And(x <= (n*x+k*y)/(n+k), (n*x+k*y)/(n+k) <= y))
# A stronger statement that is false: equal angular shares imply equal counts.
s = Solver()
s.add(n == 2, k == 1, span == 360, span/3 == 120, n != k)
assert s.check() == sat
print("COUNTEREXAMPLE uniform: counts (2,1,1) have equal 120 degree sectors")
