@include "aoc"

BEGIN {
  FS=""
}

{
  row = NR
  for (col = 1; col <= NF; col++) {
    if ($col == "#") {
      grid[row, col] = ""
    }
  }
  n_rows = NR
  n_cols = max(n_cols, NF)
}

END {
  for (row = 1; row <= n_rows - 1; row++) {
    for (col = 1; col <= n_cols - 1; col++) {
      if (!((row, col) in grid)) {
        continue
      }
      n += n_squares(row, col)
    }
  }
  print n
}
