# -*- mode: awk -*-

@include "grid"

BEGIN {
  FS = ""

  format["#"] = "█"
  format["."] = "."
  format["@"] = "@"
  format["S"] = "S"

  i = 1
}

NF != 0 {
  if (!grid::parse(regions[i])) {
    exit 1
  }
}

NF == 0 {
  NR = 0
  i++
}
