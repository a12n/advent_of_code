@namespace "grid"

function has(g, row, col) {
  return row in g && col in g[row]
}

function get(g, row, col,		def) {
  return has(g, row, col) ? g[row][col] : def
}

# Parse Awk record as grid row NR. Each field up to NF is parsed as
# grid element in the corresponding column.
function parse(g, symbols, empty,		col) {
  for (col = 1; col <= NF; col++) {
    if (awk::isarray(symbols)) {
      if ($col in symbols) {
        g[NR][col] = symbols[$col]
      } else if ($col == empty) {
        # Ignore empty
      } else {
        return 0
      }
    } else {
      g[NR][col] = $col
    }
  }
  return 1
}

function format(g, symbols, empty, min, max,		row, col, str) {
  if (!(1 in min && 2 in min &&
        1 in max && 2 in max)) {
    extent(g, min, max)
  }
  for (row = min[1]; row <= max[1]; row++) {
    for (col = min[2]; col <= max[2]; col++) {
      if (awk::isarray(symbols)) {
        if (has(g, row, col) && g[row][col] in symbols) {
          str = str symbols[g[row][col]]
        } else {
          str = str (empty ? empty : " ")
        }
      } else {
        str = str g[row][col]
      }
    }
    str = str ORS
  }
  return str
}

function extent(g, min, max,		row, col) {
  delete min[1]
  delete min[2]
  delete max[1]
  delete max[2]
  for (row in g) {
    row = int(row)
    if (!(1 in min) || row < min[1]) min[1] = row
    if (!(1 in max) || row > max[1]) max[1] = row
    for (col in g[row]) {
      col = int(col)
      if (!(2 in min) || col < min[2]) min[2] = col
      if (!(2 in max) || col > max[2]) max[2] = col
    }
  }
}
