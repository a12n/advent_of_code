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
      return ""
    }
    ans = ans c
  }
  return ans substr(pat, n + 1)
}

function unify_repeat(pat, str,		patn, strn) {
  if ((strn = length(str)) == 0) {
    return pat
  }

  if ((patn = length(pat)) > strn) {
    patn = strn
  }

  if (!(pat = unify(pat, substr(str, 1, patn)))) {
    return ""
  }

  return unify_repeat(pat, substr(str, patn + 1))
}

function shortest_pattern(str,		n, ans) {
  for (n = 1; n < length(str); n++) {
    if ((ans = unify_repeat(substr(str, 1, n), substr(str, n + 1)))) {
      printf "shortest_pattern \"%s\" = \"%s\" %d\n", str, ans, n > "/dev/stderr"
      return ans
    }
  }
  printf "shortest_pattern \"%s\"\n", str > "/dev/stderr"
  return str
}
