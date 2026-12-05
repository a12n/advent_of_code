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

function button_presses(numbers, screen, n_press,		memo, button) {
  if (must_stop(n_press, screen)) {
    return
  }

  numbers[screen] = ""

  for (button = 1; button <= NF; button++) {
    if (n_press > 3) {
      if ((screen, button) in memo) {
        continue
      }
      memo[screen, button] = ""
    }

    button_presses(numbers, eval($button, screen), n_press + 1, memo)
  }
}

NR == 1 {
  numbers[0] = ""
  button_presses(numbers, 0, 0)
  for (n in numbers) {
    sum += n
  }
  print sum
}
