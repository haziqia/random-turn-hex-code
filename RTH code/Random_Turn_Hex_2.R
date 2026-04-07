# We randomly fill (partially) a board
random_full_board <- function(N = 11, seed = NULL) {
  if (!is.null(seed)) set.seed(seed)
  
  total_hexes <- N * N
  board <- make_axial_board(N)
  board$owner <- sample(c(0, 1, 2), total_hexes, replace = TRUE)
  
  return(board)
}

# Example (Sanity check)
board5 <- random_full_board(5, seed = 352)
plot_hex_board(board5)



# We do not use this as it was inefficient
simulate_hex_fill_old <- function(board, N, p, seed=NULL) {
  if (!is.null(seed)) set.seed(seed)
  
  fill_order <- c()    # make a list of the newly filled hex ids
  
  repeat {
    empties <- which(board$owner == 0)
    if (length(empties) == 0) break
    
    idx <- sample(empties, 1)
    fill_order <- c(fill_order, idx)
    
    player <- ifelse(runif(1) < p, 1L, 2L)
    board$owner[idx] <- player
  }
  
  list(
    board = board,
    order = fill_order
  )
}

# We do use this as it is more efficient
# We randomly fill up the hex board
simulate_hex_fill <- function(board, p, seed = NULL) {
  if (!is.null(seed)) set.seed(seed)
  
  fill_order <- data.frame(q = integer(), r = integer(), player = integer())
  
  repeat {
    # Identify empty hexes by owner 
    empties <- which(board$owner == 0)
    if (length(empties) == 0) break   # board is full
    
    # Select one random empty hex 
    idx <- sample(empties, 1)
    
    # Choose which player fills it
    player <- ifelse(runif(1) < p, 1L, 2L)
    
    # We update board directly via index
    board$owner[idx] <- player
    
    # Store this newly filled hex 
    fill_order <- rbind(
      fill_order,
      data.frame(q = board$q[idx], r = board$r[idx], player = player)
    )
  }
  
  return(list(board = board, order = fill_order))
}

# We use the previous example and fill it up
final_board <- simulate_hex_fill(board5, N = 5, p = 0.5, seed = 999)
plot_hex_board(final_board$board)



# Now we find the pivotal hexes for a board
find_pivotal_hexes <- function(final_board, fill_order, N, start_empty_ids) {
  
  win1_final <- check_winner(final_board, 1, N)
  winner_final <- ifelse(win1_final, 1L, 2L)
  
  pivotal <- c()
  
  for (hex in start_empty_ids) {
    old <- final_board$owner[hex]
    
    # flip owner in place
    if (old == 1) final_board$owner[hex] <- 2 else final_board$owner[hex] <- 1
    
    # check winner after flipping
    win1 <- check_winner(final_board, 1, N)
    winner_flipped <- ifelse(win1, 1L, 2L)
    
    # flip back
    final_board$owner[hex] <- old
    
    # pivotal if flipping changes outcome
    if (winner_flipped != winner_final) {
      pivotal <- c(pivotal, hex)
    }
  }
  
  pivotal
}



# We do many simulations
pivotal_simulation <- function(board, N, p, nsim = 200) {
  
  counts <- rep(0, nrow(board))
  start_empty_ids <- which(board$owner == 0)
  
  for (i in 1:nsim) {
    sim <- simulate_hex_fill(board, p)
    final_board <- sim$board
    order <- sim$order
    
    pivots <- find_pivotal_hexes(final_board, order, N, start_empty_ids)
    counts[pivots] <- counts[pivots] + 1
  }
  
  data.frame(
    hex_id = 1:nrow(board),
    q = board$q,
    r = board$r,
    pivotal_count = counts
  )
}




# Some examples
# Our earlier example

results <- pivotal_simulation(board5, N = 5, p = 0.5, nsim = 40)
head(results[order(-results$pivotal_count), ])






# For the empty N=7 board

# Sort all the pivotal counts for an empty 7x7 board
board7 <- make_axial_board(7)
board7$owner <- 0L
plot_hex_board(board7)

set.seed(11)
results7 <- pivotal_simulation(board7, N = 7, p = 0.5, nsim = 5000)

# show all rows 
results7_sorted <- results7[order(-results7$pivotal_count), ]
print(results7_sorted[, c("hex_id","q","r","pivotal_count")])




# Example
# For partial N=11 board
board_partial_11 <- random_full_board(11, seed = 80)
plot_hex_board(board_partial_11)
set.seed(80)
results11 <- pivotal_simulation(board_partial_11, N = 11, p = 0.5, nsim = 1000)



