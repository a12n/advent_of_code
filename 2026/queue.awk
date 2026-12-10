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
