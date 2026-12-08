#!/usr/bin/gawk -E

BEGINFILE {
  FS = "[,-]"
  delete edges
}

function add_edge(edges, u, v) {
  edges[u][v] = ""
  edges[v][u] = ""
}

function remove_node(edges, u,		v) {
  for (v in edges[u]) {
    delete edges[v][u]
  }
  delete edges[u]
}

{
  for (i = 2; i <= NF; i++) {
    add_edge(edges, $1, $i)
  }
}

# 4--9--2
# |  |  |
# 1--6--5
# |  |  |
# 3--8--7
#
# corner_node(edges) == {2 3 4 7}
# corner_node(edges, 2) == {3 4 7}
# corner_node(edges, 2, 3) == {4 7}
# corner_node(edges, 2, 3, 4) == 7
function corner_node(edges,		u, v, w, r) {
  for (r in edges) {
    if (length(edges[r]) == 2 &&
        r != u && r != v && r != w) {
      return r
    }
  }
}

# 4--9
# |
# 1
#
# other_node(edges, 4, 1) == 9
function other_node(edge, u, v,		w) {
  if (!(u in edges)) {
    return
  }

  for (w in edges[u]) {
    if (w != v) {
      return w
    }
  }
}

# 4--9--2
# |  |
# 1--6
# |
# 3
#
# diagonal_node(edges, 4, 1, 9) == 6
function diagonal_node(edges, u, v, w,		r) {
  if (!(v in edges && w in edges)) {
    return
  }

  for (r in edges[v]) { # r={3 4 6}
    if (r != u && r in edges[w]) { # r={3 _ 6} in edges[w]={2 4 6}
      return r # 6
    }
  }
}

function reconstruct(edges, grid,		u, v, w) {
  u = corner_node(edges)
  v = other_node(edges, u)
  w = other_node(edges, u, v)
  reconstruct_row(edges, grid, 0, u, v, w)
}

function reconstruct_row(edges, grid, row, u, v, w,		r) {
  print "reconstruct_row:", int(row), "uvw", u, v, w

  if (!u) {
    print "preselecting corner"
    for (u in edges) {
      if (length(edges[u]) == 2) {
        break
      }
    }
    if (!u) {
      print "can't find a corner"
      exit 1
    }
    print "corner", u

    print "preselecting w for u", u
    for (w in edges[u]) {
      break
    }
    print "w", w
  }

  if (length(edges[u]) == 2) {
    # There are more layers
    # Identifiy node down
    for (v in edges[u]) {
      print "reconstruct_layers:", "considering v", v, "for w", w
      if (v != w) {
        print "reconstruct_layers:", "found v", v
        break
      }
    }
    # Identifiy node down and right
    r = diagonal_node(edges, u, v, w)
    print "reconstruct_layers:", "r", r
  }

  reconstruct_col(edges, grid, row, 0, u, v, w)
  if (v && r) {
    # More layers present, continue
    reconstruct_row(edges, grid, row + 1, v, "", r)
  }
}

# 4--9--2
# |  |  |
# 1--6--5
# |  |  |
# 3--8--7
function reconstruct_col(edges, grid, row, col, u, v, w,		r) {
  print "reconstruct_col:", int(row), int(col), "uvw", u, v, w
  grid[row][col] = u

  if (!w) {
    for (w in edges[u]) {
      print "reconstruct_border_right:", "considering w", w, "for v", v
      if (w != v) {
        print "reconstruct_border_right:", "found w", w
        break
      }
    }
  }
  remove_node(edges, u)

  if (!w || (v && w == v)) {
    print "reconstruct_border_right:", "can't find w other than the provided v", v
    return
  }

  r = diagonal_node(edges, u, v, w)
  print "reconstruct_col:", "uvwr", u, v, w, r
  reconstruct_col(edges, grid, row, col + 1, w, r, "")
}
