iterate_esn = function(esn, iterations = 1000, type = "ols",
                        pass_input_to_history = FALSE, with_feedback = 0,
                        luce = NULL, noise = 0, initial_inputs = NULL,
                        stop_ix = NULL) {
  
  n_outputs = nrow(esn$out$readout_weights)
  reservoir_states = esn$reservoir_states
  
  history_cols = if (pass_input_to_history) {
    length(reservoir_states) + n_outputs
  } else {
    length(reservoir_states)
  }
  history = matrix(0, nrow = iterations, ncol = history_cols)
  
  o = if (is.null(initial_inputs)) {
    rep(0, n_outputs)
  } else {
    initial_inputs[1, ]
  }
  
  o_hist = 0
  readouts = matrix(0, nrow = iterations, ncol = n_outputs)
  predictions = matrix(0, nrow = iterations, ncol = n_outputs)
  
  for (t in 1:iterations) {
    
    u <- matrix(c(1, o), ncol = 1)
    
    if (!is.null(stop_ix) && which(o == 1)[1] == stop_ix) { # refresh if stop index
      reservoir_states = reservoir_states * 0.1 +
        rnorm(length(reservoir_states)) * 0.01
    }
    
    reservoir_states = (1 - esn$input_bias) * reservoir_states +
      esn$input_bias * tanh(
        esn$input_weights %*% u +
          esn$reservoir_weights %*% reservoir_states
      )
    reservoir_states = reservoir_states +
      noise * rnorm(length(reservoir_states)) # add noise impulse
    
    if (pass_input_to_history) {
      o_hist = o + esn$working_memory * o_hist
      history[t, ] = c(reservoir_states, o_hist)
    } else {
      history[t, ] = reservoir_states
    }
    
    if (pass_input_to_history) {
      o = c(reservoir_states, o) %*% t(esn$out$readout_weights)
    } else {
      o = c(reservoir_states) %*% t(esn$out$readout_weights)
    }
    
    predictions[t, ] = o
    readouts[t, ] = chooser(o, luce = luce)
    
    if (nrow(initial_inputs) > t) {
      o = initial_inputs[t + 1, ]
    } else {
      o = chooser(o, luce = luce)
    }
  }
  
  list(
    history = history,
    readouts = readouts,
    reservoir_states = reservoir_states,
    predictions = predictions
  )
}


