function unify1(pat, str) {
  if (str == "?" || pat == str) {
    return pat
  } else if (pat == "?") {
    return str
  } else {
    return ""
  }
}

function unify(pat, str,		i, n, c, ans) {
  n = length(str)
  for (i = 1; i <= n; i++) {
    if (!(c = unify1(substr(pat, i, 1), substr(str, i, 1)))) {
      ans = ""
      break
    }
    ans = ans c
  }
  ans = ans substr(pat, n + 1)
  printf "unify \"%s\" \"%s\" = \"%s\"\n", pat, str, ans > "/dev/stderr"
  return ans
}

function unify_repeat(pat, str,		patn, strn) {
  if ((strn = length(str)) == 0) {
    return 1
  }

  if ((patn = length(pat)) > strn) {
    patn = strn
  }

  if (!(pat = unify(substr(pat, 1, patn), substr(str, 1, patn)))) {
    return 0
  }

  return unify_repeat(pat, substr(str, patn + 1))
}

function shortest_pattern(str, _n) {
  for (_n = 1; _n < length(str); _n++) {
    if (unify_repeat(substr(str, 1, _n), substr(str, _n + 1))) {
      printf "shortest_pattern \"%s\" = %d\n", str, _n > "/dev/stderr"
      return _n
    }
  }
  printf "shortest_pattern \"%s\"\n", str > "/dev/stderr"
  return length(str)
}
