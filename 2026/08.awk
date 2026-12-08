function quadratic(p, q, x,		d) {
  if ((d = p * p / 4 - q) < 0) {
    return 0
  }
  d = sqrt(d)
  x[1] = -p / 2 - d
  x[2] = -p / 2 + d
  return 1
}

# chars: x xx xxx xxxx xxxxx xxxxxx xxxxxxx xxxxxxxx xxxxxxxxx xxxxxxxxxx xxxxxxxxxxx
#                      11111 111112 2222222 22333333 333344444 4444455555 55555666666
# index: 0 12 345 6789 01234 567890 1234567 89012345 678901234 5678901234 56789012345
# step0: 0 1  2   3    4     5      6       7        8         9          10
#  step: 1 2  3   4    5     6      7       8        9         10         11
# Provided index and returned step are 0-based.
function index2step(i,		x) {
  # i = (n^2 + n) / 2 + k
  if (quadratic(1, -2 * i, x)) {
    return int(x[2] + 1)
  }
}

# First 0-based index at the beginning of step S substring.
#
# step0(5) = 10
# step0(4) = 6
# step0(3) = 3
# step0(2) = 1
# step0(1) = 0
function step0(s) {
  return int(((s - 1)**2 + (s - 1)) / 2)
}

# revi(5, 0) = 4
# revi(5, 1) = 3
# revi(5, 2) = 2
# revi(5, 3) = 1
# revi(5, 4) = 0
function revi(n, i) {
  return (n - 1) - i
}

# Index is 1-based.
#
# L = length of the seed
# Step N appends N characters (reversed) to the string
# Step N writes N characters (reversed) ending at offset L + (N^2 + N) / 2
#
# S = "abcde"
# L = 5
#
# N = 1, writes 1 char ending at L + (N^2 + N) / 2 = 5 + (1^2 + 1) / 2 = 6 (writes at 6)
# N = 2, writes 2 chars ending at 5 + (2^2 + 2) / 2 = 8 (writes at 7 8)
# N = 3, writes 3 chars ending at 5 + (3^2 + 3) / 2 = 11 (writes at 9 10 11)
# N = 4, writes 4 chars ending at 5 + (4^2 + 4) / 2 = 15 (writes at 12 13 14 15)
# N = 5, writes 5 chars ending at 5 + (5^2 + 5) / 2 = 20 (writes at 16 17 18 19 20)
#
# With rev:
# N = 1, reads 1 char at 1, writes ending at L + (N^2 + N) / 2 = 5 + (1^2 + 1) / 2 = 6 (writes at 1->6)
# N = 2, reads 2 chars at 2, writes ending at 5 + (2^2 + 2) / 2 = 8 (writes at 3->7 2->8)
# N = 3, reads 3 chars at 3, writes ending at 5 + (3^2 + 3) / 2 = 11 (writes at 5->9 4->10 3->11)
# N = 4, reads 4 chars at 4, writes ending at 5 + (4^2 + 4) / 2 = 15 (writes at 7->12 6->13 5->14 4->15)
# N = 5, reads 5 chars at 5, writes ending at 5 + (5^2 + 5) / 2 = 20 (writes at 9->16 8->17 7->18 6->19 5->20)
# N = 14142136, reads 14142136 chars at 14142136, writes ending at 5 + (14142136^2 + 14142136) / 2 = 100000012392316
function password_char(seed, i,		s, k) {
  print "password_char", seed, i > "/dev/stderr"

  if (i <= length(seed)) {
    print "password_char", "part of the seed" > "/dev/stderr"
    return substr(seed, i, 1)
  }

  # Translate index into the past seed generated suffix, make it
  # 0-based.
  i = i - length(seed) - 1
  print "password_char", "translated index", i > "/dev/stderr"

  # Step S generated this part of the suffix, the index is at offset K
  # into this part.
  s = index2step(i)
  k = i - step0(s)
  print "password_char", "step", s, "offset", k > "/dev/stderr"

  # What character was at position of the string which were copied by
  # step S with reversing?
  k = revi(s, k)
  print "password_char", "step", s, "unrev offset", k > "/dev/stderr"
  return password_char(seed, s + k + 1)
}

function password(seed, i, n,	s) {
  print "password", seed, i, n > "/dev/stderr"
  while (n-- != 0) {
    s = s password_char(seed, i++)
    print "password", s, length(s) > "/dev/stderr"
  }
  return s
}

/Seed/ { seed = $2 }
/Password start/ { start = $3 }
/Password length/ { len = $3 }
