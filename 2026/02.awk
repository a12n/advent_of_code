{
  gsub(/r/, 0)
  gsub(/o/, 1)
  gsub(/y/, 2)
  gsub(/g/, 3)
  gsub(/b/, 4)
  gsub(/v/, 5)
  gsub(/R/, 6)

  split($0, waypoints, "")

  PROCINFO["sorted_in"] = "@ind_num_asc"
}

function travel_distance(waypoints,  wp, total) {
  for (i in waypoints) {
    dist = waypoints[i] - wp
    total += (dist <= 0) ? (dist + 6) : dist
    wp = waypoints[i]
  }
  return total
}
