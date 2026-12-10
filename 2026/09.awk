@include "grid"

BEGIN {
  FS = ""

  parse["#"] = 0x00
  parse["|"] = 0x01
  parse["-"] = 0x02
  parse["F"] = 0x04
  parse["7"] = 0x08
  parse["L"] = 0x10
  parse["J"] = 0x20
  parse["."] = 0x3F

  format[0x00] = "█"
  format[0x01] = "│"
  format[0x02] = "─"
  format[0x04] = "┌"
  format[0x08] = "┐"
  format[0x10] = "└"
  format[0x20] = "┘"
}

{
  if (!grid::parse(board, parse)) {
    exit 1
  }
}

function decided(tile) {
  switch (tile) {
  case 0x00: # obstruction
  case 0x01: # vertical
  case 0x02: # horizontal
  case 0x04: # top left
  case 0x08: # top right
  case 0x10: # bottom left
  case 0x20: # bottom right
    return 1
  }
}

function reconstruct(grid) {
  # TODO
}

function base_time(tile) {
  switch (tile) {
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
