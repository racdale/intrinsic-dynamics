run_esn = function(esn, iterations = 1000, inputs = c(),
                    pass_input_to_history = FALSE, print_iteration = FALSE,
                    stop_ix = NULL) {
  
  reservoir_states = esn$reservoir_states
  
  if (pass_input_to_history) {
     history_cols = length(c(reservoir_states, inputs[1, ]))
  } else {
    history_cols = length(reservoir_states)
  }
  
  history = matrix(0, nrow = iterations, ncol = history_cols)
  o_hist = 0 # output history
  
  for (t in 1:iterations) {
    if (print_iteration) {
      print(t)
    }
    
    if (length(inputs) > 0) {
      ix = t %% nrow(inputs) # loop around input length
      if (ix == 0) {
        ix = nrow(inputs)
      }
      
      u = matrix(c(1, inputs[ix, ]), ncol = 1)
      
      if (!is.null(stop_ix) && which(inputs[ix, ] == 1)[1] == stop_ix) { # implement stop index (e.g., space)
        reservoir_states = reservoir_states * 0.1
      }
    } else {
      u = matrix(c(1, rep(0, ncol(esn$reservoir_weights) - 1)), ncol = 1)
    }
    
    reservoir_states = (1 - esn$input_bias) * reservoir_states +
      esn$input_bias * tanh(
        esn$input_weights %*% u +
          esn$reservoir_weights %*% reservoir_states
      )
    
    if (pass_input_to_history) {
      o_hist = inputs[ix, ] + esn$working_memory * o_hist # memory for output; not implemented here
      history[t, ] = c(unlist(reservoir_states), o_hist)
    } else {
      history[t, ] = unlist(reservoir_states)
    }
  }
  
  esn$reservoir_states = reservoir_states
  list(history = history, esn = esn)
}
