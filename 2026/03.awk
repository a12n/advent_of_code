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
