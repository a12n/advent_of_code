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
    max_side = max(grid_size - pos[1], 2 * (grid_size - pos[2]))
    for (side = 1; side <= max_side; side++) {
      n += n_squares(pos[1], pos[2], side)
    }
  }
  print n
}
