@include "blas"

BEGINFILE {
  FPAT = "([+-]?[0-9]+)|([A-Z]+)|(at|from|between)"
  delete at
  delete between
  delete from
  print "---", "Input Rules", "---" > "/dev/stderr"
}

# A
# at
# 10606
# 13707
/at/ {
  at[$1][1] = $3
  at[$1][2] = $4
  print "at:", $1, "=", $3 "," $4 > "/dev/stderr"
}

# B
# +17
# -161
# from
# A
/from/ {
  from[$1][$5][1] = $2
  from[$1][$5][2] = $3
  print "from:", $1, $5, "=", $2 "," $3 > "/dev/stderr"
}

# SHOVEL
# between
# F
# C
/between/ {
  between[$1][1] = $3
  between[$1][2] = $4
  print "between:", $1, "=", $3, $4 > "/dev/stderr"
}


function locate(x, p,		y, q, z, r) {
  if (x in at) {
    copy(at[x], p)
    return 1
  }

  if (x in from) {
    for (y in from[x]) {
      if (locate(y, p)) {
        axpy(1, from[x][y], p)
        copy(p, at[x])
        return 1
      }
    }
  }

  if (x in between) {
    if (locate(between[x][1], p) &&
        locate(between[x][2], q)) {
      axpy(1, q, p)
      scal(1/2, p)
      copy(p, at[x])
      return 1
    }
  }

  return 0
}
