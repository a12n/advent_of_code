# -*- mode: awk -*-

@include "grid"

BEGIN {
  FS = ""
  PROCINFO["sorted_in"] = "@ind_num_asc"

  format["#"] = "█"
  format["."] = "."
  format["@"] = "@"
  format["S"] = "S"

  reg = 1
}

NF != 0 {
  if (!grid::parse(regions[reg])) {
    exit 1
  }
}

NF == 0 {
  NR = 0
  reg++
}
