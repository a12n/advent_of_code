{
  num[$1]++
}

END {
  k = 3
  prod = 1
  for (i in num) {
    prod *= i
    if (--k == 0) {
      break
    }
  }
  print prod
}
