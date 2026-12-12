@include "aoc"

# For interval arithmetics and as sets of integers.
@namespace "interval"

function mk(a, b) {
  a += 0
  b += 0
  return (a < b ? a ".." b :
          b < a ? b ".." a : a)
}

function disjoint(s, t) {
  return s == "" || t == "" ||
    lower(t) > upper(s) ||
    lower(s) > upper(t)
}

# Adjacent integer intervals
function adjacent(s, t) {
  return s != "" && t != "" &&
    (upper(s) + 1) == lower(t)
}

# lower("5..10") = 5
function lower(s,		i) {
  return ((i = index(s, "..")) != 0) ? (substr(s, 1, i - 1) + 0) : s
}

# upper("5..10") = 10
function upper(s,		i) {
  return ((i = index(s, "..")) != 0) ? (substr(s, i + 2) + 0) : s
}

function add(s, t) {
  if (s == "" || t == "") {
    exit 1
  }
  return mk(lower(s) + lower(t), upper(s) + upper(t))
}

function subt(s, t) {
  if (s == "" || t == "") {
    exit 1
  }
  return mk(lower(s) - upper(t), upper(s) - lower(t))
}

function mul(s, t,		a, b, c, d, ac, ad, bc, bd) {
  if (s == "" || t == "") {
    exit 1
  }
  a = lower(s)
  b = upper(s)
  c = lower(t)
  d = upper(t)
  ac = a * c
  ad = a * d
  bc = b * c
  bd = b * d
  return mk(awk::min(awk::min(ac, ad), awk::min(bc, bd)),
            awk::max(awk::max(ac, ad), awk::max(bc, bd)))
}

function inter(s, t) {
  if (disjoint(s, t)) {
    return
  }
  return mk(awk::max(lower(s), lower(t)),
            awk::min(upper(s), upper(t)))
}

function union(s, t) {
  if (s == "") {
    return t
  } else if (t == "") {
    return s
  }
  if (disjoint(s, t)) {
    if (adjacent(s, t)) {
      return mk(lower(s), upper(t))
    } else if (adjacent(t, s)) {
      return mk(lower(t), upper(s))
    }
    return
  }
  return mk(awk::min(lower(s), lower(t)),
            awk::max(upper(s), upper(t)))
}

# Number of integer elements in the set, needs the +1.
function size(s) {
  return (s == "") ? 0 : (upper(s) - lower(s) + 1)
}

# Comparison function for asort()
function _compare(i, s, j, t) {
  if (s == "") {
    return -1
  } else if (t == "") {
    return 1
  }

  if ((a = lower(s)) < (c = lower(t))) {
    return -1
  } else if (a > c) {
    return 1
  } else {
    if ((b = upper(s)) < (d = upper(t))) {
      return -1
    } else if (b > d) {
      return 1
    } else {
      return 0
    }
  }
}

# Packed representation as string. Immutable and easy to inspect with
# a print(), but quite slow for day 11 part 2.
@namespace "interval_set"

function add(s, t,		a, i) {
  unpack(s, a)
  for (i in a) {
    a[i] = interval::add(a[i], t)
  }
  return pack(a)
}

function subt(s, t,		a, i) {
  unpack(s, a)
  for (i in a) {
    a[i] = interval::subt(a[i], t)
  }
  return pack(a)
}

function mul(s, t,		a, i) {
  unpack(s, a)
  for (i in a) {
    a[i] = interval::mul(a[i], t)
  }
  return pack(a)
}

function inter(s, t,		a, b, c, i, j) {
  if (s == "") {
    return s
  } else if (t == "") {
    return t
  }
  unpack(s, a)
  unpack(t, b)
  delete c
  for (i in a) {
    for (j in b) {
      c[length(c) + 1] = interval::inter(a[i], b[j])
    }
  }
  return pack(c)
}

function union(s, t,		a, b, j) {
  if (s == "") {
    return t
  } else if (t == "") {
    return s
  }
  unpack(s, a)
  unpack(t, b)
  for (j in b) {
    a[length(a) + 1] = b[j]
  }
  return pack(a)
}

function size(s,		a, i, n) {
  unpack(s, a)
  for (i in a) {
    n += interval::size(a[i])
  }
  return n
}

function unpack(s, a) {
  split(s, a, ",")
}

function pack(a,		n, i, j, s, t) {
  n = awk::asort(a, a, "interval::_compare")
  i = 1
  j = 2
  while (i <= n && j <= n) {
    if ((t = interval::union(a[i], a[j])) != "") {
      a[i] = t
      delete a[j]
      j++
    } else {
      i++
      j++
    }
  }

  for (i in a) {
    if (s != "") s = s ","
    s = s a[i]
  }

  return s
}
