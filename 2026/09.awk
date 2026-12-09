BEGIN {
  FS = ""
}

{
  row = NR
  for (col = 1; col <= NF; col++) {
    switch ($col) {
    case "#":
    case "-":
    case "7":
    case "F":
    case "J":
    case "L":
    case "|":
      grid[row][col] = $col
      break;
    case ".":
      # Ignore
      break;
    default:
      print "invalid input", $col, "at", row "," col > "/dev/stderr"
      exit 1
    }
  }
  n_rows = NR
  n_cols = max(n_cols, NF)
}
