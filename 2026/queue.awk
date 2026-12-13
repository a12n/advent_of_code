# Queues are associative arrays with elements stored at non-negative
# integer keys (grow indefinitely, safe for up to 2**53 elements). The
# `front` and the `size` of the queue are stored in the same array at
# special indices -1 and -2.
@namespace "queue"

function add(q, x) {
  q[addi(q)] = x
}

# Allocates a new slot in the queue array and returns its index.
function addi(q) {
  return q[-1] + q[-2]++
}

function size(q) {
  return int(q[-2])
}

function take(q,		i, x) {
  if ((i = takei(q)) != -1) {
    x = q[i]
    delete q[i]
  }
  return x
}

# Updates the queue for the front element extraction and returns the
# front index (or -1 if the queue is empty).
function takei(q) {
  if (q[-2]) {
    q[-2]--
    return q[-1]++
  }
  return -1
}

@namespace "priority_queue"

function add(q, x, p,		i) {
  i = length(q) + 1
  q[i][1] = x
  q[i][2] = p
  _up(q, i)
}

function size(q) {
  return length(q)
}

function take(q,		n, x) {
  if ((n = length(q)) != 0) {
    x = q[1][1]
    _swap(q, 1, n)
    delete q[n]
    _down(q, 1)
  }
  return x
}

function _up(q, i,		j) {
  while (i > 1) {
    j = int(i / 2)
    if (!(q[i][2] < q[j][2])) {
      break
    }
    _swap(q, i, j)
    i = j
  }
}

function _down(q, i,		j, l, r) {
  while (1) {
    j = i
    if ((l = 2 * i) <= length(q)) {
      if (q[l][2] < q[j][2]) {
        j = l
      }
      if ((r = 2 * i + 1) <= length(q)) {
        if (q[r][2] < q[j][2]) {
          j = r
        }
      }
    }
    if (j == i) {
      break
    }
    _swap(q, i, j)
    i = j
  }
}

function _swap(q, i, j,		tmp) {
  tmp = q[i][1]
  q[i][1] = q[j][1]
  q[j][1] = tmp

  tmp = q[i][2]
  q[i][2] = q[j][2]
  q[j][2] = tmp
}
