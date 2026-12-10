# -*- mode: awk -*-

@include "grid"

BEGIN {
  FS = ""

  parse["#"] = "#"
  parse["."] = "."
  parse["@"] = "@"
  parse["S"] = "S"

  format["#"] = "█"
  format["."] = "."
  format["@"] = "@"
  format["S"] = "S"

  i = 1
}

NF != 0 {
  if (!grid::parse(regions[i], parse)) {
    exit 1
  }
}

NF == 0 {
  NR = 0
  i++
}
