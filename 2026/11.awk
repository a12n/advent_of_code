#!/usr/bin/gawk -E

/acc \+/ {
  prog[NR][1] = $4
  prog[NR][2] = $5
}

/- acc/ {
  prog[NR][1] = $4
  prog[NR][2] = $3
}

/ if / {
  prog[NR][3] = $8
  prog[NR][4] = $9
}

function eval(op, a, b) {
  switch (op) {
  case "+": return a + b
  case "-": return a - b
  case "<": return a < b
  case ">": return a > b
  default: exit 1
  }
}
