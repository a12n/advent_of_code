@include "blas"

BEGINFILE {
  FPAT = "([+-]?[0-9]+)|([A-Z]+)|(at|from|between)"
  delete at
  delete between
  delete from
  delete lincomb
  print "---", "Input Rules", "---" > "/dev/stderr"
}

function fmt_pos(p) {
  return p[1] "," p[2]
}

function fmt_at(x) {
  return "at " x " = " fmt_pos(at[x])
}

function fmt_from(x, y) {
  return "from " x " = " y " + " fmt_pos(from[x][y])
}

function fmt_between(x, y, z) {
  return "between " x " = 1/2 " y " + 1/2 " z
}

function fmt_lincomb(x, y, z) {
  return "lincomb " x " = " 2 " " y " + " (-1) " " z
}

# A
# at
# 10606
# 13707
/at/ {
  at[$1][1] = $3
  at[$1][2] = $4
  print fmt_at($1) > "/dev/stderr"
}

# B
# +17
# -161
# from
# A
/from/ {
  from[$1][$5][1] = $2
  from[$1][$5][2] = $3
  print fmt_from($1, $5) > "/dev/stderr"
}

# SHOVEL
# between
# F
# C
/between/ {
  between[$1][$3][$4] = ""
  print fmt_between($1, $3, $4) > "/dev/stderr"
}

function locate(x, p,		path, a, b, q) {
  if (path ~ ("<" x ">")) {
    print "locate" path ":", "loop", x > "/dev/stderr"
    return 0
  } else {
    path = path "<" x ">"
  }

  if (x in at) {
    print "locate" path ":", fmt_at(x) > "/dev/stderr"
    blas::copy(at[x], p)
    return 1
  }

  if (x in from) {
    for (a in from[x]) {
      print "locate" path ":", fmt_from(x, a) > "/dev/stderr"
      if (locate(a, p, path)) {
        blas::axpy(1, from[x][a], p)
        blas::copy(p, at[x])
        print "locate" path ":", fmt_pos(p) > "/dev/stderr"
        return 1
      }
    }
  }

  # TODO: Merge with lincomb
  if (x in between) {
    for (a in between[x]) {
      for (b in between[x][a]) {
        print "locate" path ":", fmt_between(x, a, b) > "/dev/stderr"
        if (locate(a, p, path) &&
            locate(b, q, path)) {
          blas::axpy(1, q, p)
          blas::scal(1/2, p)
          blas::copy(p, at[x])
          print "locate" path ":", fmt_pos(p) > "/dev/stderr"
          return 1
        }
      }
    }
  }

  if (x in lincomb) {
    for (a in lincomb[x]) {
      for (b in lincomb[x][a]) {
        print "locate" path ":", fmt_lincomb(x, a, b) > "/dev/stderr"
        if (locate(a, p, path) &&
            locate(b, q, path)) {
          blas::scal(2, p)
          blas::axpy(-1, q, p)
          blas::copy(p, at[x])
          print "locate" path ":", fmt_pos(p) > "/dev/stderr"
          return 1
        }
      }
    }
  }

  print "locate" path, x ":", "none" > "/dev/stderr"
  return 0
}
