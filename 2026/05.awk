function eval(expr, n,		m, o) {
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
    while (n != 0 || !o) {
      o = (n % 8) o
      n = int(n / 8)
    }
    return o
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
