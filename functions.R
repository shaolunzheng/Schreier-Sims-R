initialize_turns_3x3 <- function() {
  list(
    "E" = c(1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,23,24,
            25,26,27,28,29,30,31,32,33,34,35,36,37,38,39,40,41,42,43,44,45,46,47,48),
    
    "R" = c(3,4,5,6,7,8,1,2,9,10,11,12,13,14,15,16,17,18,47,48,41,22,23,24,
            25,26,35,36,37,30,31,32,33,34,19,20,21,38,39,40,29,42,43,44,45,46,27,28),
    "R'" = c(7,8,1,2,3,4,5,6,9,10,11,12,13,14,15,16,17,18,35,36,37,22,23,24,
             25,26,47,48,41,30,31,32,33,34,27,28,29,38,39,40,21,42,43,44,45,46,19,20),
    
    "L" = c(1,2,3,4,5,6,7,8,11,12,13,14,15,16,9,10,33,18,19,20,21,22,39,40,
            45,26,27,28,29,30,43,44,25,34,35,36,37,38,31,32,41,42,23,24,17,46,47,48),
    "L'" = c(1,2,3,4,5,6,7,8,15,16,9,10,11,12,13,14,45,18,19,20,21,22,43,44,
             33,26,27,28,29,30,39,40,17,34,35,36,37,38,23,24,41,42,31,32,25,46,47,48),
    
    "U" = c(33,34,35,4,5,6,7,8,41,42,43,12,13,14,15,16,19,20,21,22,23,24,17,18,
            25,26,27,28,29,30,31,32,9,10,11,36,37,38,39,40,1,2,3,44,45,46,47,48),
    "U'" = c(41,42,43,4,5,6,7,8,33,34,35,12,13,14,15,16,23,24,17,18,19,20,21,22,
             25,26,27,28,29,30,31,32,1,2,3,36,37,38,39,40,9,10,11,44,45,46,47,48),
    
    "D" = c(1,2,3,4,45,46,47,8,9,10,11,12,37,38,39,16,17,18,19,20,21,22,23,24,
            27,28,29,30,31,32,25,26,33,34,35,36,5,6,7,40,41,42,43,44,13,14,15,48),
    "D'" = c(1,2,3,4,37,38,39,8,9,10,11,12,45,46,47,16,17,18,19,20,21,22,23,24,
             31,32,25,26,27,28,29,30,33,34,35,36,13,14,15,40,41,42,43,44,5,6,7,48),
    
    "F" = c(27,2,3,4,5,6,25,26,9,10,21,22,23,14,15,16,17,18,19,20,7,8,1,24,
            11,12,13,28,29,30,31,32,35,36,37,38,39,40,33,34,41,42,43,44,45,46,47,48),
    "F'" = c(23,2,3,4,5,6,21,22,9,10,25,26,27,14,15,16,17,18,19,20,11,12,13,24,
             7,8,1,28,29,30,31,32,39,40,33,34,35,36,37,38,41,42,43,44,45,46,47,48),
    
    "B" = c(1,2,17,18,19,6,7,8,31,10,11,12,13,14,29,30,15,16,9,20,21,22,23,24,
            25,26,27,28,3,4,5,32,33,34,35,36,37,38,39,40,43,44,45,46,47,48,41,42),
    "B'" = c(1,2,29,30,31,6,7,8,19,10,11,12,13,14,17,18,3,4,5,20,21,22,23,24,
             25,26,27,28,15,16,9,32,33,34,35,36,37,38,39,40,47,48,41,42,43,44,45,46)
  )
}

convert_move <- function(alg) {
  move <- c(1:n)
  for (turn in alg) {
    if(! turn %in% names(turns)) {
      stop(paste("Invalid move:", turn))
    }
    for (i in 1:n) {
      move[i] <- turns[[turn]][move[i]]
    }
  }
  return(move)
}

inverse <- function(move) {
  inverse <- c(1:n)
  for (i in 1:n) {
    inverse[move[i]] <- i
  }
  return(inverse)
}

concat_moves <- function(moves) {
  concat <- c(1:n)
  for (move in moves) {
    for (i in 1:n) {
      concat[i] <- move[concat[i]]
    }
  }
  return(concat)
}

schreiers_vector <- function(A, k) {
  U <- vector("list", n)
  U[[k]] <- convert_move("E")
  v <- rep(-1, n)
  v[k] <- 0
  counter <- 1
  while (counter > 0) {
    counter <- 0
    for (i in 1:n) {
      if (v[i] != -1) {
        for (r in 1:length(A)) {
          g <- A[[r]]
          j <- g[i]
          if (v[j] == -1) {
            v[j] <- 2*r-1
            U[[j]] <- concat_moves(c(U[i],list(g)))
            counter <- counter +1
          }
          j <- inverse(g)[i]
          if (v[j] == -1) {
            v[j] <- 2*r
            U[[j]] <- concat_moves(c(U[i],list(inverse(g))))
            counter <- counter +1
          }
        }
      }
    }
  }
  return(U)
}

generating_set <- function(A, U, U_non_null, k) {
  B <- vector("list")
  for(a in A) {
    for(u in U_non_null) {
      au <- concat_moves(c(list(u),list(a)))
      j <- au[k]
      phi <- U[[j]]
      b <- concat_moves(c(list(au),list(inverse(phi))))
      if (!any(sapply(B, identical, b))) {
        B[[length(B) + 1]] <- b
      }
    }
  }
  return(B)
}

# only works if move != "E"
pair <- function(move) {
  i <- 1
  while (move[i] == i) {
    i <- i+1
  }
  pair <- c(i,move[i])
  return(pair)
}

sims_filter <- function(A) {
  table <- matrix(vector("list", n*n), nrow = n, ncol = n)
  k <- 1
  while (k <= length(A)) {
    move <- A[[k]]
    if (identical(move, convert_move("E"))) {
      k <- k+1
    } else {
      pair <- pair(move)
      entry <- table[[pair[1], pair[2]]]
      if (is.null(entry)) {
        table[[pair[1], pair[2]]] <- move
        k <- k+1
      } else {
        A[[k]] <- concat_moves(c(list(entry),list(inverse(move))))
      }
    }
  }
  table_as_list <- as.list(table)
  table_as_list_non_empty <- table_as_list[sapply(table_as_list, function(x) length(x)>0)]
  return(table_as_list_non_empty)
}