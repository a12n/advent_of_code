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
}

function reconstruct(grid) {
  # TODO
}

function base_time(trace) {
  switch (trace) {
  case "|": return 2
  case "-": return 3
  case "F": return 5
  case "7": return 7
  case "L": return 11
  case "J": return 13
  }
}

function position_factor(row, col) {
  return 1 + (row - 1) + 1000 * (col - 1)
}

function total_time(grid,		time) {
  for (row in grid) {
    for (col in grid[row]) {
      time += base_time(grid[row][col]) * position_factor(row, col)
    }
  }
  return time
}
