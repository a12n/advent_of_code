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

# 4--9--2--0--g
# |  |  |  |  |
# 1--6--5--a--h
# |  |  |  |  |
# 3--8--7--b--i
# |  |  |  |  |
# c--d--e--f--j
# |  |  |  |  |
# k--l--m--n--o

# u=4 v=9 w=1
function diagonal(edges, u, v, w,		r) {
  print "diagonal uvw", u, v, w

  if (!(v in edges && w in edges)) {
    return r
  }

  for (r in edges[v]) { # r={3 4 6}
    if (r != u && r in edges[w]) { # r={3 _ 6} in edges[w]={2 4 6}
      print "diagonal r", r
      return r # 6
    }
  }
}
