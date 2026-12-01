# Vertex 1 is top. Its neighbours 6 and 2 form a horizontal chord.
vertices <- data.frame(x = sqrt(3) / 2 * c(0, 1, 1, 0, -1, -1),
  y = c(1, .5, -.5, -1, -.5, .5))
chord <- vertices[2, ] - vertices[6, ]
anchor <- (vertices[1, ] + (.5 - .5) * chord)
stopifnot(anchor$x == 0, anchor$y == 1, atan2(chord$y, chord$x) == 0)
