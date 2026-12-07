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
  return "(" p[1] "," p[2] ")"
}

function fmt_at(x) {
  return "at " x " = " fmt_pos(at[x])
}

function fmt_from(x, y) {
  return "from " x " = " y " + " fmt_pos(from[x][y])
}

function fmt_between(x) {
  return "between " x " = 1/2 " between[x][1] " + 1/2 " between[x][2]
}

function fmt_lincomb(x, y, z) {
  return "lincomb " x " = " lincomb[x][y][z][1] " " y " + " lincomb[x][y][z][2] " " z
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
  between[$1][1] = $3
  between[$1][2] = $4
  print fmt_between($1) > "/dev/stderr"
}

function locate(x, p,		path, y, q, z) {
  if (path ~ ("<" x ">")) {
    print "locate" path ":", "loop", x > "/dev/stderr"
    return 0
  } else {
    path = path "<" x ">"
  }
  if (x in at) {
    print "locate" path ":", fmt_at(x) > "/dev/stderr"
    copy(at[x], p)
    return 1
  }

  if (x in from) {
    for (y in from[x]) {
      print "locate" path ":", fmt_from(x, y) > "/dev/stderr"
      if (locate(y, p, path)) {
        axpy(1, from[x][y], p)
        copy(p, at[x])
        return 1
      }
    }
  }

  if (x in between) {
    print "locate" path ":", fmt_between(x) > "/dev/stderr"
    if (locate(between[x][1], p, path) &&
        locate(between[x][2], q, path)) {
      axpy(1, q, p)
      scal(1/2, p)
      copy(p, at[x])
      return 1
    }
  }

  if (x in lincomb) {
    for (y in lincomb[x]) {
      for (z in lincomb[x][y]) {
        print "locate" path ":", fmt_lincomb(x, y, z) > "/dev/stderr"
        if (locate(y, p, path) &&
            locate(z, q, path)) {
          scal(lincomb[x][y][z][1], p)
          scal(lincomb[x][y][z][2], q)
          axpy(1, q, p)
          copy(p, at[x])
          return 1
        }
      }
    }
  }

  print "locate" path, x ":", "none" > "/dev/stderr"
  return 0
}
