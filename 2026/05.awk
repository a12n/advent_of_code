function oct(n,		m, o) {
  m = 1
  o = 0
  while (n != 0) {
    o += m * (n % 8)
    m *= 10
    n = int(n / 8)
  }
  return o
}

function eval(expr, n,		m) {
  if (match(expr, /\[([0-9])\]/, m)) {
    return n * 10 + m[1]
  } else if (match(expr, /\[\*([0-9])\]/, m)) {
    return n * m[1]
  } else if (match(expr, /\[\/([0-9])\]/, m)) {
    return int(n / m[1])
  } else if (match(expr, /\[([0-9])->([0-9])\]/, m)) {
    gsub(m[1], m[2], n)
    return n
  } else if (match(expr, /\[oct\]/)) {
    return oct(n)
  } else if (match(expr, /\[bksp\]/)) {
    return int(n / 10)
  }
  exit 1
}

BEGIN {
  delete numbers
}

END {
  for (n in numbers) {
    sum += n
  }
  print sum
}
