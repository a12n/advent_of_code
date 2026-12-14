@include "aoc"

@namespace "blas"

function axpy(a, x, y) {
  y[1] += a * x[1]
  y[2] += a * x[2]
}

function scal(a, y) {
  y[1] *= a
  y[2] *= a
}

function copy(x, y) {
  y[1] = x[1]
  y[2] = x[2]
}

function asum(x) {
  return awk::abs(x[1]) + awk::abs(x[2])
}

function rot(x, y, c, s,		tmp) {
  tmp = x[1]
  y[1] =  c * x[1] + s * x[2]
  y[2] = -s * tmp + c * x[2]
}

function rot_ccw(x, y) {
  rot(x, y, 0, 1)
}

function rot_cw(x, y) {
  rot(x, y, 0, -1)
}
