BEGIN {
  FS = ""
}

function parse_trace(str) {
  switch (str) {
  case "#": return 0x00
  case "|": return 0x01
  case "-": return 0x02
  case "F": return 0x04
  case "7": return 0x08
  case "L": return 0x10
  case "J": return 0x20
  case ".": return 0x3F
  }
  return -1
}

{
  row = NR
  for (col = 1; col <= NF; col++) {
    if ((grid[row][col] = parse_trace($col)) == -1) {
      print "invalid input", $col, "at", row "," col > "/dev/stderr"
      exit 1
    }
  }
}

function decided(trace) {
  switch (trace) {
  case 0x00:                    # damaged
  case 0x01:                    # vertical
  case 0x02:                    # horizontal
  case 0x04:                    # top left
  case 0x08:                    # top right
  case 0x10:                    # bottom left
  case 0x20:                    # bottom right
    return 1
  }
}

function reconstruct(grid) {
  # TODO
}

function base_time(trace) {
  switch (trace) {
  case 0x01: return 2           # vertical
  case 0x02: return 3           # horizontal
  case 0x04: return 5           # top left
  case 0x08: return 7           # top right
  case 0x10: return 11          # bottom left
  case 0x20: return 13          # bottom right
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
