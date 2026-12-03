@include "aoc"

BEGIN {
  FS=""
}

{
  for (col = 1; col <= NF; col++) {
    if ($col == "#") {
      grid[NR, col] = ""
    }
  }
  grid_size = max(max(grid_size, NR), NF)
}

END {
  for (key in grid) {
    split(key, pos, SUBSEP)
    n += n_squares(pos[1], pos[2])
  }
  print n
}
