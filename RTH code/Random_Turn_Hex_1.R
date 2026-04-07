########################
### RANDOM-TURN HEX ####
#########################

library(ggplot2)

# Put Hex coordinates using the axial system
# Each hex cell has coordinates (q, r, s) such that q + r + s = 0
# But i dont have to represent them 
Hex <- function(q, r) list(q = q, r = r, s = -q - r)
Hex(1,2)


# Define the 6 neighboring directions
# Each hex has 6 neighbors
hex_directions <- list(
  Hex(1, 0), Hex(1, -1), Hex(0, -1),
  Hex(-1, 0), Hex(-1, 1), Hex(0, 1)
)

# Add two hex coordinates
hex_add <- function(a, b) Hex(a$q + b$q, a$r + b$r)  

# Get all 6 neighbors of a given hex
hex_neighbours <- function(hex) lapply(hex_directions, function(dir) hex_add(hex, dir))

# Create the hex board
# Generates all coordinates in (q, r) for an N×N board
# Also let us set the owner at (0 = empty)
make_axial_board <- function(N = 11) {
  board <- expand.grid(q = 0:(N-1), r = 0:(N-1))  # create all q,r pairs
  board$s <- -board$q - board$r      # compute s coordinate but we dont need to
  board$owner <- 0L               # set all hexes as empty at the start
  board
}

# Find neighbour hexes in the board

find_neighbours <- function(hex, board) {
  neighbour <- hex_neighbours(hex)  
  # Keep only neighbours that exist on the board
  do.call(rbind, lapply(neighbour, function(x) subset(board, q == x$q & r == x$r)))
}

# Check for winner via Breadth-First Search (BFS)
# Player 1: top-to-bottom (r = 0 → r = N-1)
# Player 2: left-to-right (q = 0 → q = N-1)
check_winner <- function(board, player, N) {
  visited <- matrix(FALSE, N, N)
  
  # starting edge for BFS
  if (player == 1) {
    start <- subset(board, owner == player & r == 0)
    goal_row <- N - 1 #in here 11 and then later we see
  } else {
    start <- subset(board, owner == player & q == 0)
    goal_col <- N - 1 
  }
  
  # If no pieces on initial edge, player can't have won
  if (nrow(start) == 0) return(FALSE)
  
  # Start BFS queue with initial edge hexes
  queue <- as.matrix(start[, c("q", "r")])
  
  
  # BFS loop
  while (nrow(queue) > 0) {
    node <- queue[1,, drop = FALSE]
    queue <- queue[-1,, drop = FALSE]
    q <- node[1]; r <- node[2]
    
    if (visited[q + 1, r + 1]) next
    visited[q + 1, r + 1] <- TRUE
    
    # Check if reached opposite edge
    if ((player == 1 && r == goal_row) || (player == 2 && q == goal_col))
      return(TRUE)
    
    # Explore neighbors owned by the same player
    neighs <- find_neighbours(Hex(q, r), board)
    owned <- subset(neighs, owner == player)
    
    # Loop over all neighboring hexes owned by the player
    for (i in seq_len(nrow(owned))) {
      qq <- owned$q[i]; rr <- owned$r[i]
      # Only add to queue if not visited yet
      if (!visited[qq + 1, rr + 1])
        queue <- rbind(queue, c(qq, rr))
    }
  }
  
  FALSE # no path found player hasn't won yet
}


# Random-turn simulation with probabilities
# p = probability that a random move is by Player 1
simulate_hex_game_random_prob <- function(N = 11, p = 0.5, seed = NULL) {
  if (!is.null(seed)) set.seed(seed)
  
  board <- make_axial_board(N)  #empty board
  
  repeat {
    empties <- subset(board, owner == 0)  # available hexes
    if (nrow(empties) == 0) break         # board full
    
    # Choose a random empty hex
    move <- empties[sample.int(nrow(empties), 1), ]
    
    # Decide player based on probability p
    player <- ifelse(runif(1) < p, 1L, 2L)
    
    # Assign the move
    board$owner[board$q == move$q & board$r == move$r] <- player
    
    # Check if this player just won
    if (check_winner(board, player, N)) {
      cat("Player", player, "wins!\n")
      return(board)
    }
  }
  
  board  # return final board if no winner
}

board_result <- simulate_hex_game_random_prob(N = 11, p = 0.9, seed = 40)






# Change axial to Cartesian coordinates for plotting
# We use the pointy top version
axial_to_cartesian <- function(q, r, size = 1) {
  x <- size * sqrt(3) * (q + r / 2)
  y <- size * 3/2 * r
  data.frame(x = x, y = y)
}

# Find vertices of a single hexagon
hex_vertices <- function(xc, yc, size = 1) {
  angles <- seq(0, 2*pi, length.out = 7)[-7] + pi/6
  data.frame(
    x = xc + size * cos(angles),
    y = yc + size * sin(angles)
  )
}



# Makw hex polygons for entire board so a hex board in
board_to_polygons <- function(board, size = 1) {
  do.call(rbind, lapply(1:nrow(board), function(i) {
    center <- axial_to_cartesian(board$q[i], board$r[i], size)
    df <- hex_vertices(center$x, center$y, size * 1)  # slightly smaller to avoid overlap
    df$owner <- board$owner[i]
    df$hex_id <- i
    df
  }))
}

# Plot the hex board
plot_hex_board <- function(board){
  polys <- board_to_polygons(board)
  ggplot(polys, aes(x=x, y=y, group=hex_id, fill=factor(owner))) +
    geom_polygon(color="black") +  # We highlight each hex border
    scale_fill_manual(
      values = c("0"="white", "1"="red", "2"="blue"),
      labels = c("Empty", "Red", "Blue"),
      name = "Owner"
    ) +
    coord_equal() +  
    theme_void()     
}

# Test run
# Note that this is only a random filling
# p = 0 Player 1 never moves; p = 0.5 fair coin flip p = 0.9 Player 1 moves a lot
board_result <- simulate_hex_game_random_prob(N = 11, p = 0.5, seed = 500)
plot_hex_board(board_result)



