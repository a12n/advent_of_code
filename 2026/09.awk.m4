# -*- mode: awk -*-
changecom()dnl
define(VERTICAL,     0x01)dnl
define(HORIZONTAL,   0x02)dnl
define(TOP_LEFT,     0x04)dnl
define(TOP_RIGHT,    0x08)dnl
define(BOTTOM_LEFT,  0x10)dnl
define(BOTTOM_RIGHT, 0x20)dnl
define(UNDECIDED,    0x3F)dnl
define(OBSTRUCTION,  0x40)dnl
dnl
define(UP,    1)dnl
define(LEFT,  2)dnl
define(RIGHT, 3)dnl
define(DOWN,  4)dnl
dnl

@include "grid"
@include "queue"

BEGIN {
  FS = ""

  parse["#"] = OBSTRUCTION
  parse["|"] = VERTICAL
  parse["-"] = HORIZONTAL
  parse["F"] = TOP_LEFT
  parse["7"] = TOP_RIGHT
  parse["L"] = BOTTOM_LEFT
  parse["J"] = BOTTOM_RIGHT
  parse["."] = UNDECIDED

  format[OBSTRUCTION] = "█"
  format[VERTICAL] = "│"
  format[HORIZONTAL] = "─"
  format[TOP_LEFT] = "┌"
  format[TOP_RIGHT] = "┐"
  format[BOTTOM_LEFT] = "└"
  format[BOTTOM_RIGHT] = "┘"

  opposite[UP] = DOWN
  opposite[LEFT] = RIGHT
  opposite[RIGHT] = LEFT
  opposite[DOWN] = UP

  decided[VERTICAL] = ""
  decided[HORIZONTAL] = ""
  decided[TOP_LEFT] = ""
  decided[TOP_RIGHT] = ""
  decided[BOTTOM_LEFT] = ""
  decided[BOTTOM_RIGHT] = ""

  allows[UP][OBSTRUCTION] = or(or(HORIZONTAL, BOTTOM_LEFT), BOTTOM_RIGHT)
  allows[UP][VERTICAL] = or(or(VERTICAL, TOP_LEFT), TOP_RIGHT)
  allows[UP][HORIZONTAL] = or(or(HORIZONTAL, BOTTOM_LEFT), BOTTOM_RIGHT)
  allows[UP][TOP_LEFT] = or(or(HORIZONTAL, BOTTOM_LEFT), BOTTOM_RIGHT)
  allows[UP][TOP_RIGHT] = or(or(HORIZONTAL, BOTTOM_LEFT), BOTTOM_RIGHT)
  allows[UP][BOTTOM_LEFT] = or(or(VERTICAL, TOP_LEFT), TOP_RIGHT)
  allows[UP][BOTTOM_RIGHT] = or(or(VERTICAL, TOP_LEFT), TOP_RIGHT)

  allows[LEFT][OBSTRUCTION] = or(or(VERTICAL, TOP_RIGHT), BOTTOM_RIGHT)
  allows[LEFT][VERTICAL] = or(or(VERTICAL, TOP_RIGHT), BOTTOM_RIGHT)
  allows[LEFT][HORIZONTAL] = or(or(HORIZONTAL, TOP_LEFT), BOTTOM_LEFT)
  allows[LEFT][TOP_LEFT] = or(or(VERTICAL, TOP_RIGHT), BOTTOM_RIGHT)
  allows[LEFT][TOP_RIGHT] = or(or(HORIZONTAL, TOP_LEFT), BOTTOM_LEFT)
  allows[LEFT][BOTTOM_LEFT] = or(or(VERTICAL, TOP_RIGHT), BOTTOM_RIGHT)
  allows[LEFT][BOTTOM_RIGHT] = or(or(HORIZONTAL, TOP_LEFT), BOTTOM_LEFT)

  allows[RIGHT][OBSTRUCTION] = or(or(VERTICAL, TOP_LEFT), BOTTOM_LEFT)
  allows[RIGHT][VERTICAL] = or(or(VERTICAL, TOP_LEFT), BOTTOM_LEFT)
  allows[RIGHT][HORIZONTAL] = or(or(HORIZONTAL, TOP_RIGHT), BOTTOM_RIGHT)
  allows[RIGHT][TOP_LEFT] = or(or(HORIZONTAL, TOP_RIGHT), BOTTOM_RIGHT)
  allows[RIGHT][TOP_RIGHT] = or(or(VERTICAL, TOP_LEFT), BOTTOM_LEFT)
  allows[RIGHT][BOTTOM_LEFT] = or(or(HORIZONTAL, TOP_RIGHT), BOTTOM_RIGHT)
  allows[RIGHT][BOTTOM_RIGHT] = or(or(VERTICAL, TOP_LEFT), BOTTOM_LEFT)

  allows[DOWN][OBSTRUCTION] = or(or(HORIZONTAL, TOP_LEFT), TOP_RIGHT)
  allows[DOWN][VERTICAL] = or(or(VERTICAL, BOTTOM_LEFT), BOTTOM_RIGHT)
  allows[DOWN][HORIZONTAL] = or(or(HORIZONTAL, TOP_LEFT), TOP_RIGHT)
  allows[DOWN][TOP_LEFT] = or(or(VERTICAL, BOTTOM_LEFT), BOTTOM_RIGHT)
  allows[DOWN][TOP_RIGHT] = or(or(VERTICAL, BOTTOM_LEFT), BOTTOM_RIGHT)
  allows[DOWN][BOTTOM_LEFT] = or(or(HORIZONTAL, TOP_LEFT), TOP_RIGHT)
  allows[DOWN][BOTTOM_RIGHT] = or(or(HORIZONTAL, TOP_LEFT), TOP_RIGHT)

  base_time[VERTICAL] = 2
  base_time[HORIZONTAL] = 3
  base_time[TOP_LEFT] = 5
  base_time[TOP_RIGHT] = 7
  base_time[BOTTOM_LEFT] = 11
  base_time[BOTTOM_RIGHT] = 13
}

function reconstruct(board,		row, col, q, p, tile, neighbor) {
  for (row in board) {
    for (col in board[row]) {
      if (board[row][col] != OBSTRUCTION && !(board[row][col] in decided)) {
        queue::add(qu, row "," col)
      }
    }
  }

  while (queue::size(qu) != 0) {
    split(queue::take(qu), p, ",")
    row = p[1]
    col = p[2]

    if (board[row][col] == OBSTRUCTION || board[row][col] in decided) {
      continue
    }

    neighbor[UP] = grid::get(board, row - 1, col, OBSTRUCTION)
    neighbor[LEFT] = grid::get(board, row, col - 1, OBSTRUCTION)
    neighbor[RIGHT] = grid::get(board, row, col + 1, OBSTRUCTION)
    neighbor[DOWN] = grid::get(board, row + 1, col, OBSTRUCTION)

    and_mask = UNDECIDED
    for (dir in neighbor) {
      or_mask = 0
      if (neighbor[dir] == OBSTRUCTION) {
        or_mask = allows[opposite[dir]][OBSTRUCTION]
      } else if (neighbor[dir] == UNDECIDED) {
        or_mask = UNDECIDED
      } else {
        for (tile in decided) {
          or_mask = or(or_mask, allows[opposite[dir]][and(neighbor[dir], tile)])
        }
      }
      and_mask = and(and_mask, or_mask)
    }

    tile = and(board[row][col], and_mask)
    if (tile != board[row][col]) {
      board[row][col] = tile
      if (grid::has(board, row - 1, col)) queue::add(qu, (row - 1) "," col)
      if (grid::has(board, row, col - 1)) queue::add(qu, row "," (col - 1))
      if (grid::has(board, row, col + 1)) queue::add(qu, row "," (col + 1))
      if (grid::has(board, row + 1, col)) queue::add(qu, (row + 1) "," col)
    }
  }
}

function total_time(board,		time) {
  for (row in board) {
    for (col in board[row]) {
      time += base_time[board[row][col]] * position_factor(row, col)
    }
  }
  return time
}

function position_factor(row, col) {
  return 1 + (row - 1) + 1000 * (col - 1)
}

{
  if (!grid::parse(board, parse)) {
    exit 1
  }
}
