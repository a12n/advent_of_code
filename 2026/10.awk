# -*- mode: awk -*-

@include "blas"
@include "grid"
@include "queue"

function pack_state(robots,		i, s) {
  for (i in robots) {
    s = s (s ? "," : "") robots[i][1]
    s = s "," robots[i][2]
  }
  return s
}

function unpack_state(s, robots,		a, i) {
  split(s, a, ",")
  for (i in robots) {
    robots[i][1] = a[2 * i - 1]
    robots[i][2] = a[2 * i]
  }
}

function finished(robots, shelters,		i) {
  for (i in robots) {
    if (robots[i][1] != shelters[i][1] ||
        robots[i][2] != shelters[i][2]) {
      return 0
    }
  }
  return 1
}

# Maximal taxicab distance from all robot/shelter pairs.
function heuristic(robots, shelters,		i, hi, h, u) {
  for (i in robots) {
    blas::copy(shelters[i], u)
    blas::axpy(-1, robots[i], u)
    h = max(h, blas::asum(u))
  }
  return h
}

# FIXME: Takes ~5 min to find the solution for the puzzle input.
function fewest_instructions(region, robots, shelters,		state, state2, dists, i, qu, robots2, dist, drow, dcol) {
  delete dists
  delete qu
  delete robots2

  state = pack_state(robots)
  dists[state] = 0
  priority_queue::add(qu, state, 0 + heuristic(robots, shelters))

  while (priority_queue::size(qu) != 0) {
    state = priority_queue::take(qu)
    dist = dists[state]
    unpack_state(state, robots)

    if (finished(robots, shelters)) {
      print "done", dist > "/dev/stderr"
      return dist
    }

    for (drow = -1; drow <= 1; drow++) {
      for (dcol = -1; dcol <= 1; dcol++) {
        if (drow == dcol || drow == -dcol) {
          continue
        }

        for (i in robots) {
          if (grid::get(region, robots[i][1] + drow, robots[i][2] + dcol, "#") == "#") {
            robots2[i][1] = robots[i][1]
            robots2[i][2] = robots[i][2]
          } else {
            robots2[i][1] = robots[i][1] + drow
            robots2[i][2] = robots[i][2] + dcol
          }
        }

        state2 = pack_state(robots2)
        if (state2 in dists && dists[state2] <= (dist + 1)) {
          continue
        }
        dists[state2] = dist + 1
        priority_queue::add(qu, state2, (dist + 1) + heuristic(robots2, shelters))
      }
    }
  }
}

function find_robots(region, robots, shelters,		row, col, i) {
  delete robots
  delete shelters

  for (row in region) {
    for (col in region[row]) {
      if (region[row][col] == "@") {
        i = length(robots) + 1
        print "find_robots", "robot", i, "at", row, col > "/dev/stderr"
        robots[i][1] = row
        robots[i][2] = col
      } else if (region[row][col] == "S") {
        # XXX: Shelter coordinates are expected in the same order as
        # the corresponding robots. It's true for sample and puzzle
        # input, but may not be true in general.
        i = length(shelters) + 1
        print "find_robots", "shelter", i, "at", row, col > "/dev/stderr"
        shelters[i][1] = row
        shelters[i][2] = col
      }
    }
  }
}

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

END {
  prod = 1
  for (reg in regions) {
    printf(reg ORS grid::format(regions[reg], format, ".")) > "/dev/stderr"
    find_robots(regions[reg], robots, shelters)
    prod *= move_robots(regions[reg], robots, shelters)
  }
  print prod
}
