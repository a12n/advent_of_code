BEGIN {
  FS=""
}

{
  for (col = 1; col <= NF; col++) {
    if ($col == "#") {
      grid[NR, col] = ""
    }
  }
}
