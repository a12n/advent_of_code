@include "aoc"

@namespace "interval"

# mk(s) -> empty
# mk(s, 1) -> [1, 1]
# mk(s, 1, 5) -> [1, 5]
# mk(s, "-inf", 15) -> (-∞, 15]
# mk(s, 0, "+inf") -> [0, ∞)
# mk(s, "-inf", "+inf") -> (-∞, ∞)
function mk(s, a, b) {
  # Make from single endpoint
  if (b == "") {
    b = a
  }

  # Make empty
  if (a == "") {
    s[1] = 0
    s[2] = -1
    return
  }

  # Make from endpoints
  a += 0
  b += 0
  if (b < a) {
    s[1] = b
    s[2] = a
  } else {
    s[1] = a
    s[2] = b
  }
}

function empty(s) {
  return s[1] > s[2]
}

function disjoint(s, t) {
  return t[1] > s[2] || s[1] > t[2]
}

# Adjacent integer intervals
function adjacent(s, t) {
  return (s[2] + 1) == t[1]
}

function lower(s) {
  return s[1]
}

function upper(s) {
  return s[2]
}

# S += T
function add(s, t) {
  if (isarray(t)) {
    s[1] += t[1]
    s[2] += t[2]
  } else {
    s[1] += t
    s[2] += t
  }
}

# S -= T
function subt(s, t) {
  if (isarray(t)) {
    s[1] -= t[2]
    s[2] -= t[1]
  } else {
    s[1] -= t
    s[2] -= t
  }
}

# S *= T
function mul(s, t,		ac, ad, bc, bd) {
  if (isarray(t)) {
    ac = s[1] * t[1]
    ad = s[1] * t[2]
    bc = s[2] * t[1]
    bd = s[2] * t[2]
    s[1] = awk::min(awk::min(ac, ad), awk::min(bc, bd))
    s[2] = awk::max(awk::max(ac, ad), awk::max(bc, bd))
  } else {
    ac = s[1] * t
    bc = s[2] * t
    s[1] = awk::min(ac, bc)
    s[2] = awk::max(ac, bc)
  }
}

# S = S ∩ T
function inter(s, t) {
  if (disjoint(s, t)) {
    mk(s)
  } else {
    s[1] = awk::max(s[1], t[1])
    s[2] = awk::min(s[2], t[2])
  }
}

# S = S ∪ T
function union(s, t) {
  if (empty(s)) {
    s[1] = t[1]
    s[2] = t[2]
    return 1
  }

  if (empty(t)) {
    return 1
  }

  if (disjoint(s, t)) {
    # Try merging adjacent disjoint intervals
    if (adjacent(s, t)) {
      s[2] = t[2]
      return 1
    } else if (adjacent(t, s)) {
      s[1] = t[1]
      return 1
    } else {
      return 0
    }
  }

  # Overlapping
  s[1] = awk::min(s[1], t[1])
  s[2] = awk::max(s[2], t[2])
  return 1
}

#
function width(s) {
  return empty(s) ? 0 : (s[2] - s[1])
}

function size(s) {
  return empty(s) ? 0 : (s[2] - s[1] + 1)
}

function format(s,		str) {
  if (empty(s)) {
    str = "Ø"
  } else{
    if (s[1] == ("-inf"+0)) {
      str = str "-∞"
    } else {
      str = str s[1]
    }
    if (s[2] != s[1]) {
      str = str ".."
      if (s[2] == ("+inf"+0)) {
        str = str "∞"
      } else {
        str = str s[2]
      }
    }
  }
  return str
}
