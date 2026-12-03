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
  size = max(max(size, NR), NF)
}
