#' Define a NNDE model with one time series
#'
#' `NNDE()` constructs a neural network difference equation (NNDE) model. NNDEs
#' use neural networks to learn unknown nonlinear relationships from time series
#' data. `NNDE()` builds a discrete-time UDE for state variables \eqn{u_t} and
#' covariates \eqn{X_t} using a neural network, with weights \eqn{w} and
#' biases \eqn{b}, to represent the right-hand side of the difference equation
#' \deqn{\Delta u = u_{t+1} - u_t = NN(u_t,X_t;w,b)}
#'
#' @param data A wide-format data frame of observed state variables over time.
#' Each state variable should be in its own column and all columns must be numeric.
#' Do not include extraneous columns or metadata (e.g., species names, functional groups, or site identifiers),
#' because all columns besides time will be interpreted as state variables.
#' @param covariates A data frame of observed covariates (e.g., environmental
#' conditions) over time. This data frame must have the same column
#' name for time as the primary dataset, but the time points do not need to
#' match because the values of the covariates between time points included in
#' the data frame `covariates` are interpolated using a linear spline. Optional.
#' @param time_column_name The column in `data` and `covariates` that contains
#' the time data, indicating when the observations were made.
#' @param hidden_units Number of neurons in the single hidden layer.
#' @param seed Fixed random seed for repeatable results.
#' @param proc_weight Weight of the process error term \eqn{\nu_t} in the loss
#' function. The process weight controls how closely the model predictions
#' match the state estimates \eqn{\hat{u}_t}.
#' @param obs_weight Weight of the observation error term \eqn{\epsilon_t} in the loss
#' function. The observation weight controls how closely the state estimates
#' \eqn{\hat{u}_t} match the observations \eqn{y_t}. Smaller values of the observation weight
#' correspond to datasets with larger amounts of observation error and vice versa.
#' @param reg_weight Weight \eqn{\lambda} of the regularization penalty term in the loss
#' function.
#' @param reg_type Type of regularization used to mitigate overfitting.
#' Options are either "L1" (LASSO) or "L2" (ridge regression). The penalty term
#' added to the loss function is either the sum of the absolute value of
#' coefficients (L1) or the sum of squared coefficients (L2). Generally, the
#' default of "L2" should be used.
#' @param extrap_l Extrapolation length scale parameter for forecasting. `extrap_l` controls
#' how quickly correlations decay with distance between points (i.e., how wiggly the function is).
#' Small values lead to fast decay and the extrapolation reverts to the prior mean
#' quickly beyond the observed data. Large values lead to slow decay and the extrapolation
#' stays similar to the last trend for a longer period.
#' @param extrap_rho Extrapolation marginal SD parameter for forecasting.
#' `extrap_rho` controls the magnitude of the extrapolation. Small values lead to
#' narrow confidence intervals, large values lead to wide confidence intervals.
#' @param bayesian Logical (`TRUE` or `FALSE`) for whether or not the UDE is a
#' Bayesian UDE.
#' @param uid A timestamp string that serves as a unique identifier to save the
#' model into Julia. It is not recommended to modify this parameter.
#'
#' @return An untrained NNDE model containing all the defined parameters.
#' @export
#'
#' @examples
#' print("NNDE")
NNDE <- function(
    data,
    covariates = NULL,
    time_column_name = "time",
    hidden_units = 10,
    seed = 1,
    proc_weight = 1.0,
    obs_weight = 1.0,
    reg_weight = 10^-6,
    reg_type = "L2",
    extrap_l = 0.25,
    extrap_rho = 0.1,
    bayesian = FALSE,
    uid = gsub(x=format(Sys.time(), "%Y%m%d%H%M%OS6"),pattern = "[.]",replacement="")
){
  if (!all(sapply(data, is.numeric))) {
    stop("Non-numeric columns detected in the data frame. Model not constructed. ",
         "Please include only numeric data with each state variable in its own column.")
  }
  if (sd(as.matrix(data[, setdiff(names(data), time_column_name)]), na.rm = TRUE) > 1) {
    warning("Model performance may be improved by scaling the data through transformation or relativization. ",
            "Package options include relativization by column maximum (rel_colmax) and min-max normalization (rel_minmax).")
  }
  model_type <- ifelse(bayesian,"BayesianNODE","NNDE")
  JuliaCall::julia_assign(paste0("data_julia_",uid),convert_column_types(data))
  if(is.null(covariates)){
    JuliaCall::julia_eval(paste0("julia_model_",uid,"=", model_type,
                                 "(data_julia_",uid,
                                 ",time_column_name=\"",time_column_name,"\"",
                                 ",hidden_units=",hidden_units,
                                 ",seed=",seed,
                                 ",proc_weight=",proc_weight,
                                 ",obs_weight=",obs_weight,
                                 ",reg_weight=",reg_weight,
                                 ",reg_type=\"",reg_type,"\"",
                                 ",l=",extrap_l,
                                 ",extrap_rho=",extrap_rho,")"),
                          need_return = "Julia")
  }else{
    JuliaCall::julia_assign(paste0("covariates_julia_",uid),convert_column_types(covariates))
    JuliaCall::julia_eval(paste0("julia_model_",uid,"=",model_type,
                                 "(data_julia_",uid,
                                 ",covariates_julia_",uid,
                                 ",time_column_name=\"",time_column_name,"\"",
                                 ",hidden_units=",hidden_units,
                                 ",seed=",seed,
                                 ",proc_weight=",proc_weight,
                                 ",obs_weight=",obs_weight,
                                 ",reg_weight=",reg_weight,
                                 ",reg_type=\"",reg_type,"\"",
                                 ",l=",extrap_l,
                                 ",extrap_rho=",extrap_rho,")"),
                          need_return = "Julia")
  }
  return(paste0("julia_model_",uid))
}

#' Define a NNDE model with multiple time series
#'
#' `multi_NNDE()` constructs a neural network difference equation (NNDE) model for
#' multiple time series. NNDEs use neural networks to learn unknown nonlinear relationships
#' from time series data. `multi_NNDE()` builds a discrete-time UDE for state variables
#' \eqn{u_t} and covariates \eqn{X_t} in series \eqn{i} using a neural network, with weights \eqn{w} and
#' biases \eqn{b}, to represent the right-hand side of the difference equation
#' \deqn{\Delta u_i = u_{i,t+1} - u_{i,t} = NN(u_{i,t},x_{i,t};w,b)}
#'
#' @param data A wide-format data frame of observed state variables over time.
#' Each state variable should be in its own column and all columns except series must be numeric.
#' Do not include extraneous columns or metadata (e.g., species names or functional groups),
#' because all columns besides time and series will be interpreted as state variables.
#' @param covariates A data frame of observed covariates (e.g., environmental
#' conditions) over time. This data frame must have the same column names for
#' time and series as the primary dataset. The number of series must be equivalent
#' in the covariates and observed state variables data frames, but the time points
#' do not need to match because the values of the covariates between time points included in
#' the data frame `covariates` are interpolated using a linear spline. Optional.
#' @param time_column_name The column in `data` and `covariates` that contains
#' the time data, indicating when the observations were made.
#' @param series_column_name The column in `data` and `covariates` that contains
#' the series data, indicating the identifying information for the observations.
#' @param hidden_units Number of neurons in the single hidden layer.
#' @param seed Fixed random seed for repeatable results.
#' @param proc_weight Weight of the process error term \eqn{\nu_t} in the loss
#' function. The process weight controls how closely the model predictions
#' match the state estimates \eqn{\hat{u}_t}.
#' @param obs_weight Weight of the observation error term \eqn{\epsilon_t} in the loss
#' function. The observation weight controls how closely the state estimates
#' \eqn{\hat{u}_t} match the observations \eqn{y_t}. Smaller values of the observation weight
#' correspond to datasets with larger amounts of observation error and vice versa.
#' @param reg_weight Weight \eqn{\lambda} of the regularization penalty term in the loss
#' function.
#' @param reg_type Type of regularization used to mitigate overfitting.
#' Options are either "L1" (LASSO) or "L2" (ridge regression). The penalty term
#' added to the loss function is either the sum of the absolute value of
#' coefficients (L1) or the sum of squared coefficients (L2). Generally, the
#' default of "L2" should be used.
#' @param extrap_l Extrapolation length scale parameter for forecasting. `extrap_l` controls
#' how quickly correlations decay with distance between points (i.e., how wiggly the function is).
#' Small values lead to fast decay and the extrapolation reverts to the prior mean
#' quickly beyond the observed data. Large values lead to slow decay and the extrapolation
#' stays similar to the last trend for a longer period.
#' @param extrap_rho Extrapolation marginal SD parameter for forecasting.
#' `extrap_rho` controls the magnitude of the extrapolation. Small values lead to
#' narrow confidence intervals, large values lead to wide confidence intervals.
#' @param bayesian Logical (`TRUE` or `FALSE`) for whether or not the UDE is a
#' Bayesian UDE.
#' @param uid A timestamp string that serves as a unique identifier to save the
#' model into Julia. It is not recommended to modify this parameter.
#'
#' @return An untrained NNDE model containing all the defined parameters.
#' @export
#'
#' @examples
#' print("NNDE")
multi_NNDE <- function(
    data,
    covariates = NULL,
    time_column_name = "time",
    series_column_name = "series",
    hidden_units = 10,
    seed = 1,
    proc_weight = 1.0,
    obs_weight = 1.0,
    reg_weight = 10^-6,
    reg_type = "L2",
    extrap_l = 0.25,
    extrap_rho = 0.1,
    bayesian = FALSE,
    uid = gsub(x=format(Sys.time(), "%Y%m%d%H%M%OS6"),pattern = "[.]",replacement="")
){
  if (!all(sapply(data[, names(data) != series_column_name], is.numeric))) {
    stop("Non-numeric columns detected in the data frame. Model not constructed. ",
         "Please include only numeric data with each state variable in its own column.")
  }
  if (sd(as.matrix(data[, setdiff(names(data), c(time_column_name, series_column_name))]), na.rm = TRUE) > 1) {
    warning("Model performance may be improved by scaling the data through transformation or relativization. ",
            "Package options include relativization by column maximum (rel_colmax) and min-max normalization (rel_minmax).")
  }
  model_type <- ifelse(bayesian,"BayesianNODE","MultiNNDE")
  JuliaCall::julia_assign(paste0("data_julia_",uid),convert_column_types(data))
  if(is.null(covariates)){
    JuliaCall::julia_eval(paste0("julia_model_",uid,"=",model_type,
                                 "(data_julia_",uid,
                                 ",time_column_name=\"",time_column_name,"\"",
                                 ",series_column_name=\"",series_column_name,"\"",
                                 ",hidden_units=",hidden_units,
                                 ",seed=",seed,
                                 ",proc_weight=",proc_weight,
                                 ",obs_weight=",obs_weight,
                                 ",reg_weight=",reg_weight,
                                 ",reg_type=\"",reg_type,"\"",
                                 ",l=",extrap_l,
                                 ",extrap_rho=",extrap_rho,")"),
                          need_return = "Julia")
  }else{
    JuliaCall::julia_assign(paste0("covariates_julia_",uid),convert_column_types(covariates))
    JuliaCall::julia_eval(paste0("julia_model_",uid,"=",model_type,
                                 "(data_julia_",uid,
                                 ",covariates_julia_",uid,
                                 ",time_column_name=\"",time_column_name,"\"",
                                 ",series_column_name=\"",series_column_name,"\"",
                                 ",hidden_units=",hidden_units,
                                 ",seed=",seed,
                                 ",proc_weight=",proc_weight,
                                 ",obs_weight=",obs_weight,
                                 ",reg_weight=",reg_weight,
                                 ",reg_type=\"",reg_type,"\"",
                                 ",l=",extrap_l,
                                 ",extrap_rho=",extrap_rho,")"),
                          need_return = "Julia")
  }
  return(paste0("julia_model_",uid))
}

#' Define a custom difference UDE with one time series
#'
#' `custom_difference()` constructs a universal dynamic equation (UDE) model
#' for one time series based on known functional forms in a user-defined difference function `step`.
#' These discrete-time models embed neural networks in the right-hand side of a system of difference equations
#' \deqn{u_{t+1}=f(u_t,X_t,t,NN(u_t,X_t);\theta)}
#' where \eqn{u_t} is a vector of state variables, \eqn{X_t} is a vector of covariates,
#' \eqn{t} is time, \eqn{NN} is the output layer of a neural network, and
#' \eqn{\theta} is a set of parameters including the weights and biases of the neural network.
#'
#' @param data A wide-format data frame of observed state variables over time.
#' Each state variable should be in its own column and all columns must be numeric.
#' Do not include extraneous columns or metadata (e.g., species names, functional groups, or site identifiers),
#' because all columns besides time will be interpreted as state variables.
#' @param step A user-defined function of the form `step(u,X,nn,p,t)` where
#' `u` stores the value of the state variables, `X` stores the optional covariates,
#' `nn` stores the neural network outputs, `p` stores the model parameters, and `t` is time.
#' @param initial_parameters A named list containing the model parameters stored
#' in `p`.
#' @param covariates A data frame of observed covariates (e.g., environmental
#' conditions) over time. This data frame must have the same column
#' name for time as the primary dataset, but the time points do not need to
#' match because the values of the covariates between time points included in
#' the data frame `covariates` are interpolated using a linear spline. Optional.
#' @param neural_network_inputs An integer or integer vector specifying which state variable
#' indices in \eqn{u} feed into the neural network (e.g., `1` to use \eqn{u_1},
#' or `c(1, 3)` to use \eqn{u_1} and \eqn{u_3}).
#' @param neural_network_outputs An integer specifying the number of output nodes produced
#' by the neural network (e.g., `1`).
#' @param hidden_units Number of neurons in the single hidden layer.
#' @param time_column_name The column in `data` and `covariates` that contains
#' the time data, indicating when the observations were made.
#' @param proc_weight Weight of the process error term \eqn{\nu_t} in the loss
#' function. The process weight controls how closely the model predictions
#' match the state estimates \eqn{\hat{u}_t}.
#' @param obs_weight Weight of the observation error term \eqn{\epsilon_t} in the loss
#' function. The observation weight controls how closely the state estimates
#' \eqn{\hat{u}_t} match the observations \eqn{y_t}. Smaller values of the observation weight
#' correspond to datasets with larger amounts of observation error and vice versa.
#' @param reg_weight Weight \eqn{\lambda} of the regularization penalty term in the loss
#' function.
#' @param reg_type Type of regularization used to mitigate overfitting.
#' Options are either "L1" (LASSO) or "L2" (ridge regression). The penalty term
#' added to the loss function is either the sum of the absolute value of
#' coefficients (L1) or the sum of squared coefficients (L2). Generally, the
#' default of "L2" should be used.
#' @param extrap_l Extrapolation length scale parameter for forecasting. `extrap_l` controls
#' how quickly correlations decay with distance between points (i.e., how wiggly the function is).
#' Small values lead to fast decay and the extrapolation reverts to the prior mean
#' quickly beyond the observed data. Large values lead to slow decay and the extrapolation
#' stays similar to the last trend for a longer period.
#' @param extrap_rho Extrapolation marginal SD parameter for forecasting.
#' `extrap_rho` controls the magnitude of the extrapolation. Small values lead to
#' narrow confidence intervals, large values lead to wide confidence intervals.
#' @param bayesian Logical (`TRUE` or `FALSE`) for whether or not the UDE is a
#' Bayesian UDE.
#' @param uid A timestamp string that serves as a unique identifier to save the
#' model into Julia. It is not recommended to modify this parameter.
#'
#' @return An untrained custom difference UDE model containing all the defined parameters.
#' @export
#'
#' @examples
#' print("test")
custom_difference <- function(
    data,
    step,
    initial_parameters,
    covariates = NULL,
    neural_network_inputs = 1,
    neural_network_outputs = 1,
    hidden_units = 10,
    time_column_name = "time",
    proc_weight = 1.0,
    obs_weight = 1.0,
    reg_weight = 10^-6,
    reg_type = "L2",
    extrap_l = 0.25,
    extrap_rho = 0.1,
    bayesian = FALSE,
    uid = gsub(x=format(Sys.time(), "%Y%m%d%H%M%OS6"),pattern = "[.]",replacement="")
) {
  if (!all(sapply(data, is.numeric))) {
    stop("Non-numeric columns detected in the data frame. Model not constructed. ",
         "Please include only numeric data with each state variable in its own column.")
  }
  if (sd(as.matrix(data[, setdiff(names(data), time_column_name)]), na.rm = TRUE) > 1) {
    warning("Model performance may be improved by scaling the data through transformation or relativization. ",
            "Package options include relativization by column maximum (rel_colmax) and min-max normalization (rel_minmax).")
  }
  if (length(initial_parameters) == 1) {
    initial_parameters$dummy_param <- 0
    warning("User-defined model includes only a single parameter, which causes issues with Zygote.jl (Julia's automatic differentiation library). ",
            "Adding 'dummy_param = 0' to initial_parameters so ComponentArrays.jl through Zygote.jl can construct a proper vector. ",
            "This will not affect the model.")
  }
  model_type <- ifelse(bayesian,"BayesianUDE","CustomDifference")

  if(is.character(step)) {
    JuliaCall::julia_eval(paste0('include("', step, '")'))
    JuliaCall::julia_eval("f_julia = step")
  }
  else{
    translated_function <- R_to_Julia(step)
    JuliaCall::julia_eval(paste("f_julia = ", translated_function))
  }

  JuliaCall::julia_assign(paste0("p_julia_",uid),initial_parameters)
  JuliaCall::julia_eval(paste0("p_julia_",uid," = NamedTuple(p_julia_",uid,")"), need_return = "Julia")
  JuliaCall::julia_assign(paste0("data_julia_",uid),convert_column_types(data))
  JuliaCall::julia_assign(paste0("inputs_julia_",uid),neural_network_inputs)
  JuliaCall::julia_assign(paste0("outputs_julia_",uid),neural_network_outputs)
  JuliaCall::julia_assign(paste0("hidden_units_julia_",uid),hidden_units)

  JuliaCall::julia_eval(paste0("step_",uid,", parameters_",uid," = build_custom_diffs_function_R(f_julia,p_julia_",uid,",inputs_julia_",uid,",hidden_units_julia_",uid,",outputs_julia_",uid,")"))

  if(is.null(covariates)){
    JuliaCall::julia_eval(paste0("julia_model_",uid,"=",model_type,
                                 "(data_julia_",uid,
                                 ",step_",uid,
                                 ",parameters_",uid,
                                 ",time_column_name=\"",time_column_name,"\"",
                                 ",proc_weight=",proc_weight,
                                 ",obs_weight=",obs_weight,
                                 ",reg_weight=",reg_weight,
                                 ",reg_type=\"",reg_type,"\"",
                                 ",l=",extrap_l,
                                 ",extrap_rho=",extrap_rho,")"),
                          need_return = "Julia")
  }else{
    JuliaCall::julia_assign(paste0("covariates_julia_",uid),convert_column_types(covariates))
    JuliaCall::julia_eval(paste0("julia_model_",uid,"=",model_type,
                                 "(data_julia_",uid,
                                 ",covariates_julia_",uid,
                                 ",step_",uid,
                                 ",parameters_",uid,
                                 ",time_column_name=\"",time_column_name,"\"",
                                 ",proc_weight=",proc_weight,
                                 ",obs_weight=",obs_weight,
                                 ",reg_weight=",reg_weight,
                                 ",reg_type=\"",reg_type,"\"",
                                 ",l=",extrap_l,
                                 ",extrap_rho=",extrap_rho,")"),
                          need_return = "Julia")
  }
  return(paste0("julia_model_",uid))
}

#' Define a custom difference UDE with multiple time series
#'
#'`multi_custom_difference()` constructs a universal dynamic equation (UDE) model
#' for multiple time series based on known functional forms in a user-defined difference function `step`.
#' These discrete-time models embed neural networks in the right-hand side of a system of difference equations
#' \deqn{u_{i,t+1}=f(u_{i,t},i,X_{i,t},t,NN(u_{i,t},X_{i,t});\theta)}
#' where \eqn{u_t} is a vector of state variables, \eqn{X_t} is a vector of covariates,
#' \eqn{t} is time, \eqn{i} is series, \eqn{NN} is the output layer of a neural network, and
#' \eqn{\theta} is a set of parameters including the weights and biases of the neural network.
#'
#' @param data A wide-format data frame of observed state variables over time.
#' Each state variable should be in its own column and all columns except series must be numeric.
#' Do not include extraneous columns or metadata (e.g., species names or functional groups),
#' because all columns besides time and series will be interpreted as state variables.
#' @param step A user-defined function of the form `step(u,i,X,nn,p,t)` where
#' `u` stores the value of the state variables, `i` is an index for each time series,
#' `X` stores the optional covariates, `nn` stores the neural network outputs,
#' `p` stores the model parameters, and `t` is time.
#' @param initial_parameters A named list containing the model parameters stored
#' in `p`.
#' @param covariates A data frame of observed covariates (e.g., environmental
#' conditions) over time. This data frame must have the same column names for
#' time and series as the primary dataset. The number of series must be equivalent
#' in the covariates and observed state variables data frames, but the time points
#' do not need to match because the values of the covariates between time points included in
#' the data frame `covariates` are interpolated using a linear spline. Optional.
#' @param neural_network_inputs An integer or integer vector specifying which state variable
#' indices in \eqn{u} feed into the neural network (e.g., `1` to use \eqn{u_1},
#' or `c(1, 3)` to use \eqn{u_1} and \eqn{u_3}).
#' @param neural_network_outputs An integer specifying the number of output nodes produced
#' by the neural network (e.g., `1`).
#' @param hidden_units Number of neurons in the single hidden layer.
#' @param time_column_name The column in `data` and `covariates` that contains
#' the time data, indicating when the observations were made.
#' @param series_column_name The column in `data` and `covariates` that contains
#' the series data, indicating the identifying information for the observations.
#' @param proc_weight Weight of the process error term \eqn{\nu_t} in the loss
#' function. The process weight controls how closely the model predictions
#' match the state estimates \eqn{\hat{u}_t}.
#' @param obs_weight Weight of the observation error term \eqn{\epsilon_t} in the loss
#' function. The observation weight controls how closely the state estimates
#' \eqn{\hat{u}_t} match the observations \eqn{y_t}. Smaller values of the observation weight
#' correspond to datasets with larger amounts of observation error and vice versa.
#' @param reg_weight Weight \eqn{\lambda} of the regularization penalty term in the loss
#' function.
#' @param reg_type Type of regularization used to mitigate overfitting.
#' Options are either "L1" (LASSO) or "L2" (ridge regression). The penalty term
#' added to the loss function is either the sum of the absolute value of
#' coefficients (L1) or the sum of squared coefficients (L2). Generally, the
#' default of "L2" should be used.
#' @param extrap_l Extrapolation length scale parameter for forecasting. `extrap_l` controls
#' how quickly correlations decay with distance between points (i.e., how wiggly the function is).
#' Small values lead to fast decay and the extrapolation reverts to the prior mean
#' quickly beyond the observed data. Large values lead to slow decay and the extrapolation
#' stays similar to the last trend for a longer period.
#' @param extrap_rho Extrapolation marginal SD parameter for forecasting.
#' `extrap_rho` controls the magnitude of the extrapolation. Small values lead to
#' narrow confidence intervals, large values lead to wide confidence intervals.
#' @param bayesian Logical (`TRUE` or `FALSE`) for whether or not the UDE is a
#' Bayesian UDE.
#' @param uid A timestamp string that serves as a unique identifier to save the
#' model into Julia. It is not recommended to modify this parameter.
#'
#' @return An untrained custom difference UDE model containing all the defined parameters.
#' @export
#'
#' @examples
#' print("test")
multi_custom_difference <- function(
    data,
    step,
    initial_parameters,
    covariates = NULL,
    neural_network_inputs = 1,
    neural_network_outputs = 1,
    hidden_units = 10,
    time_column_name = "time",
    series_column_name = "series",
    proc_weight = 1.0,
    obs_weight = 1.0,
    reg_weight = 10^-6,
    reg_type = "L2",
    extrap_l = 0.25,
    extrap_rho = 0.1,
    bayesian = FALSE,
    uid = gsub(x=format(Sys.time(), "%Y%m%d%H%M%OS6"),pattern = "[.]",replacement="")
){
  if (!all(sapply(data[, names(data) != series_column_name], is.numeric))) {
    stop("Non-numeric columns detected in the data frame. Model not constructed. ",
         "Please include only numeric data with each state variable in its own column.")
  }
  if (sd(as.matrix(data[, setdiff(names(data), c(time_column_name, series_column_name))]), na.rm = TRUE) > 1) {
    warning("Model performance may be improved by scaling the data through transformation or relativization. ",
            "Package options include relativization by column maximum (rel_colmax) and min-max normalization (rel_minmax).")
  }
  if (length(initial_parameters) == 1) {
    initial_parameters$dummy_param <- 0
    warning("User-defined model includes only a single parameter, which causes issues with Zygote.jl (Julia's automatic differentiation library). ",
            "Adding 'dummy_param = 0' to initial_parameters so ComponentArrays.jl through Zygote.jl can construct a proper vector. ",
            "This will not affect the model.")
  }
  model_type <- ifelse(bayesian,"BayesianUDE","MultiCustomDifference")

  if(is.character(step)) {
    JuliaCall::julia_eval(paste0('include("', step, '")'))
    JuliaCall::julia_eval("f_julia = step")
  }
  else{
    translated_function <- R_to_Julia(step)
    JuliaCall::julia_eval(paste("f_julia = ", translated_function))
  }

  JuliaCall::julia_assign(paste0("p_julia_",uid),initial_parameters)
  JuliaCall::julia_eval(paste0("p_julia_",uid," = NamedTuple(p_julia_",uid,")"), need_return = "Julia")
  JuliaCall::julia_assign(paste0("data_julia_",uid),convert_column_types(data))
  JuliaCall::julia_assign(paste0("inputs_julia_",uid),neural_network_inputs)
  JuliaCall::julia_assign(paste0("outputs_julia_",uid),neural_network_outputs)
  JuliaCall::julia_assign(paste0("hidden_units_julia_",uid),hidden_units)

  JuliaCall::julia_eval(paste0("step_",uid,", parameters_",uid," = build_multi_custom_diffs_function_R(f_julia,p_julia_",uid,",inputs_julia_",uid,",hidden_units_julia_",uid,",outputs_julia_",uid,")"))

  if(is.null(covariates)){
    JuliaCall::julia_eval(paste0("julia_model_",uid,"=",model_type,
                                 "(data_julia_",uid,",step_",uid,",parameters_",uid,",time_column_name=\"",time_column_name,"\"",
                                 ",series_column_name=\"",series_column_name,"\"",
                                 ",proc_weight=",proc_weight,
                                 ",obs_weight=",obs_weight,
                                 ",reg_weight=",reg_weight,
                                 ",reg_type=\"",reg_type,"\"",
                                 ",l=",extrap_l,
                                 ",extrap_rho=",extrap_rho,")"),
                          need_return = "Julia")
  }else{
    JuliaCall::julia_assign(paste0("covariates_julia_",uid),convert_column_types(covariates))
    JuliaCall::julia_eval(paste0("julia_model_",uid,"=",model_type,
                                 "(data_julia_",uid,",covariates_julia_",uid,",step_",uid,",parameters_",uid,",time_column_name=\"",time_column_name,"\"",
                                 ",series_column_name=\"",series_column_name,"\"",
                                 ",proc_weight=",proc_weight,
                                 ",obs_weight=",obs_weight,
                                 ",reg_weight=",reg_weight,
                                 ",reg_type=\"",reg_type,"\"",
                                 ",l=",extrap_l,
                                 ",extrap_rho=",extrap_rho,")"),
                          need_return = "Julia")
  }
  return(paste0("julia_model_",uid))
}

#' Define a NODE model with one time series
#'
#' `NODE()` constructs a neural ordinary differential equation (NODE) model. NODEs
#' use neural networks to learn unknown nonlinear relationships from time series
#' data. `NODE()` builds a continuous-time UDE for state variables \eqn{u_t} and
#' covariates \eqn{X_t} using a neural network, with weights \eqn{w} and
#' biases \eqn{b}, to represent the right-hand side of the differential equation
#' \deqn{\frac{du}{dt} = NN(u_t,X_t;w,b)}
#'
#' @param data A wide-format data frame of observed state variables over time.
#' Each state variable should be in its own column and all columns must be numeric.
#' Do not include extraneous columns or metadata (e.g., species names, functional groups, or site identifiers),
#' because all columns besides time will be interpreted as state variables.
#' @param covariates A data frame of observed covariates (e.g., environmental
#' conditions) over time. This data frame must have the same column
#' name for time as the primary dataset, but the time points do not need to
#' match because the values of the covariates between time points included in
#' the data frame `covariates` are interpolated using a linear spline. Optional.
#' @param time_column_name The column in `data` and `covariates` that contains
#' the time data, indicating when the observations were made.
#' @param hidden_units Number of neurons in the single hidden layer.
#' @param seed Fixed random seed for repeatable results.
#' @param proc_weight Weight of the process error term \eqn{\nu_t} in the loss
#' function. The process weight controls how closely the model predictions
#' match the state estimates \eqn{\hat{u}_t}.
#' @param obs_weight Weight of the observation error term \eqn{\epsilon_t} in the loss
#' function. The observation weight controls how closely the state estimates
#' \eqn{\hat{u}_t} match the observations \eqn{y_t}. Smaller values of the observation weight
#' correspond to datasets with larger amounts of observation error and vice versa.
#' @param reg_weight Weight \eqn{\lambda} of the regularization penalty term in the loss
#' function.
#' @param reg_type Type of regularization used to mitigate overfitting.
#' Options are either "L1" (LASSO) or "L2" (ridge regression). The penalty term
#' added to the loss function is either the sum of the absolute value of
#' coefficients (L1) or the sum of squared coefficients (L2). Generally, the
#' default of "L2" should be used.
#' @param extrap_l Extrapolation length scale parameter for forecasting. `extrap_l` controls
#' how quickly correlations decay with distance between points (i.e., how wiggly the function is).
#' Small values lead to fast decay and the extrapolation reverts to the prior mean
#' quickly beyond the observed data. Large values lead to slow decay and the extrapolation
#' stays similar to the last trend for a longer period.
#' @param extrap_rho Extrapolation marginal SD parameter for forecasting.
#' `extrap_rho` controls the magnitude of the extrapolation. Small values lead to
#' narrow confidence intervals, large values lead to wide confidence intervals.
#' @param bayesian Logical (`TRUE` or `FALSE`) for whether or not the UDE is a
#' Bayesian UDE.
#' @param uid A timestamp string that serves as a unique identifier to save the
#' model into Julia. It is not recommended to modify this parameter.
#'
#' @return An untrained NODE model containing all the defined parameters.
#' @export
#'
#' @examples
#' print("NODE")
NODE <- function(
    data,
    covariates = NULL,
    time_column_name = "time",
    hidden_units = 10,
    seed = 1,
    proc_weight = 1.0,
    obs_weight = 1.0,
    reg_weight = 10^-6,
    reg_type = "L2",
    extrap_l = 0.25,
    extrap_rho = 0.1,
    bayesian = FALSE,
    uid = gsub(x=format(Sys.time(), "%Y%m%d%H%M%OS6"),pattern = "[.]",replacement="")
){
  if (!all(sapply(data, is.numeric))) {
    stop("Non-numeric columns detected in the data frame. Model not constructed. ",
         "Please include only numeric data with each state variable in its own column.")
  }
  if (sd(as.matrix(data[, setdiff(names(data), time_column_name)]), na.rm = TRUE) > 1) {
    warning("Model performance may be improved by scaling the data through transformation or relativization. ",
            "Package options include relativization by column maximum (rel_colmax) and min-max normalization (rel_minmax).")
  }
  model_type <- ifelse(bayesian,"BayesianNODE","NODE")
  JuliaCall::julia_assign(paste0("data_julia_",uid),convert_column_types(data))
  if(is.null(covariates)){
    JuliaCall::julia_eval(paste0("julia_model_",uid,"=", model_type,
                                 "(data_julia_",uid,
                                 ",time_column_name=\"",time_column_name,"\"",
                                 ",hidden_units=",hidden_units,
                                 ",seed=",seed,
                                 ",proc_weight=",proc_weight,
                                 ",obs_weight=",obs_weight,
                                 ",reg_weight=",reg_weight,
                                 ",reg_type=\"",reg_type,"\"",
                                 ",l=",extrap_l,
                                 ",extrap_rho=",extrap_rho,")"),
                          need_return = "Julia")
  }else{
    JuliaCall::julia_assign(paste0("covariates_julia_",uid),convert_column_types(covariates))
    JuliaCall::julia_eval(paste0("julia_model_",uid,"=",model_type,
                                 "(data_julia_",uid,
                                 ",covariates_julia_",uid,
                                 ",time_column_name=\"",time_column_name,"\"",
                                 ",hidden_units=",hidden_units,
                                 ",seed=",seed,
                                 ",proc_weight=",proc_weight,
                                 ",obs_weight=",obs_weight,
                                 ",reg_weight=",reg_weight,
                                 ",reg_type=\"",reg_type,"\"",
                                 ",l=",extrap_l,
                                 ",extrap_rho=",extrap_rho,")"),
                          need_return = "Julia")
  }
  return(paste0("julia_model_",uid))
}

#' Define a NODE model with multiple time series
#'
#' `multi_NODE()` constructs a neural ordinary differential equation (NODE) model
#' for multiple time series. NODEs use neural networks to learn unknown
#' nonlinear relationships from time series data. `multi_NODE()` builds
#' a continuous-time UDE for state variables \eqn{u_t} and covariates \eqn{X_t}
#' in series \eqn{i} using a neural network, with weights \eqn{w} and
#' biases \eqn{b}, to represent the right-hand side of the differential equation
#' \deqn{\frac{du}{dt} = NN(u_{i,t},x_{i,t};w,b)}
#'
#' @param data A wide-format data frame of observed state variables over time.
#' Each state variable should be in its own column and all columns except series must be numeric.
#' Do not include extraneous columns or metadata (e.g., species names or functional groups),
#' because all columns besides time and series will be interpreted as state variables.
#' @param covariates A data frame of observed covariates (e.g., environmental
#' conditions) over time. This data frame must have the same column names for
#' time and series as the primary dataset. The number of series must be equivalent
#' in the covariates and observed state variables data frames, but the time points
#' do not need to match because the values of the covariates between time points included in
#' the data frame `covariates` are interpolated using a linear spline. Optional.
#' @param time_column_name The column in `data` and `covariates` that contains
#' the time data, indicating when the observations were made.
#' @param series_column_name The column in `data` and `covariates` that contains
#' the series data, indicating the identifying information for the observations.
#' @param hidden_units Number of neurons in the single hidden layer.
#' @param seed Fixed random seed for repeatable results.
#' @param proc_weight Weight of the process error term \eqn{\nu_t} in the loss
#' function. The process weight controls how closely the model predictions
#' match the state estimates \eqn{\hat{u}_t}.
#' @param obs_weight Weight of the observation error term \eqn{\epsilon_t} in the loss
#' function. The observation weight controls how closely the state estimates
#' \eqn{\hat{u}_t} match the observations \eqn{y_t}. Smaller values of the observation weight
#' correspond to datasets with larger amounts of observation error and vice versa.
#' @param reg_weight Weight \eqn{\lambda} of the regularization penalty term in the loss
#' function.
#' @param reg_type Type of regularization used to mitigate overfitting.
#' Options are either "L1" (LASSO) or "L2" (ridge regression). The penalty term
#' added to the loss function is either the sum of the absolute value of
#' coefficients (L1) or the sum of squared coefficients (L2). Generally, the
#' default of "L2" should be used.
#' @param extrap_l Extrapolation length scale parameter for forecasting. `extrap_l` controls
#' how quickly correlations decay with distance between points (i.e., how wiggly the function is).
#' Small values lead to fast decay and the extrapolation reverts to the prior mean
#' quickly beyond the observed data. Large values lead to slow decay and the extrapolation
#' stays similar to the last trend for a longer period.
#' @param extrap_rho Extrapolation marginal SD parameter for forecasting.
#' `extrap_rho` controls the magnitude of the extrapolation. Small values lead to
#' narrow confidence intervals, large values lead to wide confidence intervals.
#' @param bayesian Logical (`TRUE` or `FALSE`) for whether or not the UDE is a
#' Bayesian UDE.
#' @param uid A timestamp string that serves as a unique identifier to save the
#' model into Julia. It is not recommended to modify this parameter.
#'
#' @return An untrained NODE model containing all the defined parameters.
#' @export
#'
#' @examples
#' print("test")
multi_NODE <- function(
    data,
    covariates = NULL,
    time_column_name = "time",
    series_column_name = "series",
    hidden_units = 10,
    seed = 1,
    proc_weight = 1.0,
    obs_weight = 1.0,
    reg_weight = 10^-6,
    reg_type = "L2",
    extrap_l = 0.25,
    extrap_rho = 0.1,
    bayesian = FALSE,
    uid = gsub(x=format(Sys.time(), "%Y%m%d%H%M%OS6"),pattern = "[.]",replacement="")
){
  if (!all(sapply(data[, names(data) != series_column_name], is.numeric))) {
    stop("Non-numeric columns detected in the data frame. Model not constructed. ",
         "Please include only numeric data with each state variable in its own column.")
  }
  if (sd(as.matrix(data[, setdiff(names(data), c(time_column_name, series_column_name))]), na.rm = TRUE) > 1) {
    warning("Model performance may be improved by scaling the data through transformation or relativization. ",
            "Package options include relativization by column maximum (rel_colmax) and min-max normalization (rel_minmax).")
  }
  model_type <- ifelse(bayesian,"BayesianNODE","MultiNODE")
  JuliaCall::julia_assign(paste0("data_julia_",uid),convert_column_types(data))
  if(is.null(covariates)){
    JuliaCall::julia_eval(paste0("julia_model_",uid,"=",model_type,
                                 "(data_julia_",uid,
                                 ",time_column_name=\"",time_column_name,"\"",
                                 ",series_column_name=\"",series_column_name,"\"",
                                 ",hidden_units=",hidden_units,
                                 ",seed=",seed,
                                 ",proc_weight=",proc_weight,
                                 ",obs_weight=",obs_weight,
                                 ",reg_weight=",reg_weight,
                                 ",reg_type=\"",reg_type,"\"",
                                 ",l=",extrap_l,
                                 ",extrap_rho=",extrap_rho,")"),
                          need_return = "Julia")
  }else{
    JuliaCall::julia_assign(paste0("covariates_julia_",uid),convert_column_types(covariates))
    JuliaCall::julia_eval(paste0("julia_model_",uid,"=",model_type,
                                 "(data_julia_",uid,
                                 ",covariates_julia_",uid,
                                 ",time_column_name=\"",time_column_name,"\"",
                                 ",series_column_name=\"",series_column_name,"\"",
                                 ",hidden_units=",hidden_units,
                                 ",seed=",seed,
                                 ",proc_weight=",proc_weight,
                                 ",obs_weight=",obs_weight,
                                 ",reg_weight=",reg_weight,
                                 ",reg_type=\"",reg_type,"\"",
                                 ",l=",extrap_l,
                                 ",extrap_rho=",extrap_rho,")"),
                          need_return = "Julia")
  }
  return(paste0("julia_model_",uid))
}

#' Define a custom derivatives UDE with one time series
#'
#' `custom_derivatives()` constructs a universal dynamic equation (UDE) model
#' for one time series based on known functional forms in a user-defined derivatives function `derivs`.
#' These continuous-time models embed neural networks in the right-hand side of a system of differential equations
#' \deqn{\frac{du}{dt}=f(u_t,X_t,t,NN(u_t,X_t);\theta)}
#' where \eqn{u_t} is a vector of state variables, \eqn{X_t} is a vector of covariates,
#' \eqn{t} is time, \eqn{NN} is the output layer of a neural network, and
#' \eqn{\theta} is a set of parameters including the weights and biases of the neural network.
#'
#' @param data A wide-format data frame of observed state variables over time.
#' Each state variable should be in its own column and all columns must be numeric.
#' Do not include extraneous columns or metadata (e.g., species names, functional groups, or site identifiers),
#' because all columns besides time will be interpreted as state variables.
#' @param derivs A user-defined function of the form `derivs(u,X,nn,p,t)` where
#' `u` stores the value of the state variables, `X` stores the optional covariates,
#' `nn` stores the neural network outputs, `p` stores the model parameters, and `t` is time.
#' @param initial_parameters A named list containing the model parameters stored
#' in `p`.
#' @param covariates A data frame of observed covariates (e.g., environmental
#' conditions) over time. This data frame must have the same column
#' name for time as the primary dataset, but the time points do not need to
#' match because the values of the covariates between time points included in
#' the data frame `covariates` are interpolated using a linear spline. Optional.
#' @param neural_network_inputs An integer or integer vector specifying which state variable
#' indices in \eqn{u} feed into the neural network (e.g., `1` to use \eqn{u_1},
#' or `c(1, 3)` to use \eqn{u_1} and \eqn{u_3}).
#' @param neural_network_outputs An integer specifying the number of output nodes produced
#' by the neural network (e.g., `1`).
#' @param hidden_units Number of neurons in the single hidden layer.
#' @param time_column_name The column in `data` and `covariates` that contains
#' the time data, indicating when the observations were made.
#' @param proc_weight Weight of the process error term \eqn{\nu_t} in the loss
#' function. The process weight controls how closely the model predictions
#' match the state estimates \eqn{\hat{u}_t}.
#' @param obs_weight Weight of the observation error term \eqn{\epsilon_t} in the loss
#' function. The observation weight controls how closely the state estimates
#' \eqn{\hat{u}_t} match the observations \eqn{y_t}. Smaller values of the observation weight
#' correspond to datasets with larger amounts of observation error and vice versa.
#' @param reg_weight Weight \eqn{\lambda} of the regularization penalty term in the loss
#' function.
#' @param reg_type Type of regularization used to mitigate overfitting.
#' Options are either "L1" (LASSO) or "L2" (ridge regression). The penalty term
#' added to the loss function is either the sum of the absolute value of
#' coefficients (L1) or the sum of squared coefficients (L2). Generally, the
#' default of "L2" should be used.
#' @param extrap_l Extrapolation length scale parameter for forecasting. `extrap_l` controls
#' how quickly correlations decay with distance between points (i.e., how wiggly the function is).
#' Small values lead to fast decay and the extrapolation reverts to the prior mean
#' quickly beyond the observed data. Large values lead to slow decay and the extrapolation
#' stays similar to the last trend for a longer period.
#' @param extrap_rho Extrapolation marginal SD parameter for forecasting.
#' `extrap_rho` controls the magnitude of the extrapolation. Small values lead to
#' narrow confidence intervals, large values lead to wide confidence intervals.
#' @param bayesian Logical (`TRUE` or `FALSE`) for whether or not the UDE is a
#' Bayesian UDE.
#' @param uid A timestamp string that serves as a unique identifier to save the
#' model into Julia. It is not recommended to modify this parameter.
#'
#' @return An untrained custom derivatives UDE model containing all the defined parameters.
#' @export
#'
#' @examples
#' print("test")
custom_derivatives <- function(
    data,
    derivs,
    initial_parameters,
    covariates = NULL,
    neural_network_inputs = 1,
    neural_network_outputs = 1,
    hidden_units = 10,
    time_column_name = "time",
    proc_weight = 1.0,
    obs_weight = 1.0,
    reg_weight = 10^-6,
    reg_type = "L2",
    extrap_l = 0.25,
    extrap_rho = 0.1,
    bayesian = FALSE,
    uid = gsub(x=format(Sys.time(), "%Y%m%d%H%M%OS6"),pattern = "[.]",replacement="")
){
  if (!all(sapply(data, is.numeric))) {
    stop("Non-numeric columns detected in the data frame. Model not constructed. ",
         "Please include only numeric data with each state variable in its own column.")
  }
  if (sd(as.matrix(data[, setdiff(names(data), time_column_name)]), na.rm = TRUE) > 1) {
    warning("Model performance may be improved by scaling the data through transformation or relativization. ",
            "Package options include relativization by column maximum (rel_colmax) and min-max normalization (rel_minmax).")
  }
  if (length(initial_parameters) == 1) {
    initial_parameters$dummy_param <- 0
    warning("User-defined model includes only a single parameter, which causes issues with Zygote.jl (Julia's automatic differentiation library). ",
            "Adding 'dummy_param = 0' to initial_parameters so ComponentArrays.jl through Zygote.jl can construct a proper vector. ",
            "This will not affect the model.")
  }
  model_type <- ifelse(bayesian,"BayesianUDE","CustomDerivatives")

  if(is.character(derivs)) {
    JuliaCall::julia_eval(paste0('include("', derivs, '")'))
    JuliaCall::julia_eval("f_julia = derivs")
  }
  else{
    translated_function <- R_to_Julia(derivs)
    JuliaCall::julia_eval(paste("f_julia = ", translated_function))
  }

  JuliaCall::julia_assign(paste0("p_julia_",uid),initial_parameters)
  JuliaCall::julia_eval(paste0("p_julia_",uid," = NamedTuple(p_julia_",uid,")"), need_return = "Julia")
  JuliaCall::julia_assign(paste0("data_julia_",uid),convert_column_types(data))
  JuliaCall::julia_assign(paste0("inputs_julia_",uid),neural_network_inputs)
  JuliaCall::julia_assign(paste0("outputs_julia_",uid),neural_network_outputs)
  JuliaCall::julia_assign(paste0("hidden_units_julia_",uid),hidden_units)

  JuliaCall::julia_eval(paste0("deriv_",uid,", parameters_",uid," = build_custom_derivs_function_R(f_julia,p_julia_",uid,",inputs_julia_",uid,",hidden_units_julia_",uid,",outputs_julia_",uid,")"))

  if(is.null(covariates)){
    JuliaCall::julia_eval(paste0("julia_model_",uid,"=",model_type,
                                 "(data_julia_",uid,
                                 ",deriv_",uid,
                                 ",parameters_",uid,
                                 ",time_column_name=\"",time_column_name,"\"",
                                 ",proc_weight=",proc_weight,
                                 ",obs_weight=",obs_weight,
                                 ",reg_weight=",reg_weight,
                                 ",reg_type=\"",reg_type,"\"",
                                 ",l=",extrap_l,
                                 ",extrap_rho=",extrap_rho,")"),
                          need_return = "Julia")
  }else{
    JuliaCall::julia_assign(paste0("covariates_julia_",uid),convert_column_types(covariates))
    JuliaCall::julia_eval(paste0("julia_model_",uid,"=",model_type,
                                 "(data_julia_",uid,
                                 ",covariates_julia_",uid,
                                 ",deriv_",uid,
                                 ",parameters_",uid,
                                 ",time_column_name=\"",time_column_name,"\"",
                                 ",proc_weight=",proc_weight,
                                 ",obs_weight=",obs_weight,
                                 ",reg_weight=",reg_weight,
                                 ",reg_type=\"",reg_type,"\"",
                                 ",l=",extrap_l,
                                 ",extrap_rho=",extrap_rho,")"),
                          need_return = "Julia")
  }
  return(paste0("julia_model_",uid))
}

#' Define a custom derivatives UDE with multiple time series
#'
#' `multi_custom_derivatives()` constructs a universal dynamic equation (UDE) model
#' for multiple time series based on known functional forms in a user-defined derivatives function `derivs`.
#' These continuous-time models embed neural networks in the right-hand side of a system of differential equations
#' \deqn{\frac{du}{dt}=f(u_{i,t},i,x_{i,t},t,NN(u_{i,t},x_{i,t});\theta)}
#' where \eqn{u_t} is a vector of state variables, \eqn{X_t} is a vector of covariates,
#' \eqn{t} is time, \eqn{i} is series, \eqn{NN} is the output layer of a neural network, and
#' \eqn{\theta} is a set of parameters including the weights and biases of the neural network.
#'
#' @param data A wide-format data frame of observed state variables over time.
#' Each state variable should be in its own column and all columns except series must be numeric.
#' Do not include extraneous columns or metadata (e.g., species names or functional groups),
#' because all columns besides time and series will be interpreted as state variables.
#' @param derivs A user-defined function of the form `derivs(u,i,X,nn,p,t)` where
#' `u` stores the value of the state variables, `i` is an index for each time series,
#' `X` stores the optional covariates, `nn` stores the neural network outputs,
#' `p` stores the model parameters, and `t` is time.
#' @param initial_parameters A named list containing the model parameters stored
#' in `p`.
#' @param covariates A data frame of observed covariates (e.g., environmental
#' conditions) over time. This data frame must have the same column names for
#' time and series as the primary dataset. The number of series must be equivalent
#' in the covariates and observed state variables data frames, but the time points
#' do not need to match because the values of the covariates between time points included in
#' the data frame `covariates` are interpolated using a linear spline. Optional.
#' @param neural_network_inputs An integer or integer vector specifying which state variable
#' indices in \eqn{u} feed into the neural network (e.g., `1` to use \eqn{u_1},
#' or `c(1, 3)` to use \eqn{u_1} and \eqn{u_3}).
#' @param neural_network_outputs An integer specifying the number of output nodes produced
#' by the neural network (e.g., `1`).
#' @param hidden_units Number of neurons in the single hidden layer.
#' @param time_column_name The column in `data` and `covariates` that contains
#' the time data, indicating when the observations were made.
#' @param series_column_name The column in `data` and `covariates` that contains
#' the series data, indicating the identifying information for the observations.
#' @param proc_weight Weight of the process error term \eqn{\nu_t} in the loss
#' function. The process weight controls how closely the model predictions
#' match the state estimates \eqn{\hat{u}_t}.
#' @param obs_weight Weight of the observation error term \eqn{\epsilon_t} in the loss
#' function. The observation weight controls how closely the state estimates
#' \eqn{\hat{u}_t} match the observations \eqn{y_t}. Smaller values of the observation weight
#' correspond to datasets with larger amounts of observation error and vice versa.
#' @param reg_weight Weight \eqn{\lambda} of the regularization penalty term in the loss
#' function.
#' @param reg_type Type of regularization used to mitigate overfitting.
#' Options are either "L1" (LASSO) or "L2" (ridge regression). The penalty term
#' added to the loss function is either the sum of the absolute value of
#' coefficients (L1) or the sum of squared coefficients (L2). Generally, the
#' default of "L2" should be used.
#' @param extrap_l Extrapolation length scale parameter for forecasting. `extrap_l` controls
#' how quickly correlations decay with distance between points (i.e., how wiggly the function is).
#' Small values lead to fast decay and the extrapolation reverts to the prior mean
#' quickly beyond the observed data. Large values lead to slow decay and the extrapolation
#' stays similar to the last trend for a longer period.
#' @param extrap_rho Extrapolation marginal SD parameter for forecasting.
#' `extrap_rho` controls the magnitude of the extrapolation. Small values lead to
#' narrow confidence intervals, large values lead to wide confidence intervals.
#' @param bayesian Logical (`TRUE` or `FALSE`) for whether or not the UDE is a
#' Bayesian UDE.
#' @param uid A timestamp string that serves as a unique identifier to save the
#' model into Julia. It is not recommended to modify this parameter.
#'
#' @return An untrained custom derivatives UDE model containing all the defined parameters.
#' @export
#'
#' @examples
#' print("test")
multi_custom_derivatives <- function(
    data,
    derivs,
    initial_parameters,
    covariates = NULL,
    neural_network_inputs = 1,
    neural_network_outputs = 1,
    hidden_units = 10,
    time_column_name = "time",
    series_column_name = "series",
    proc_weight = 1.0,
    obs_weight = 1.0,
    reg_weight = 10^-6,
    reg_type = "L2",
    extrap_l = 0.25,
    extrap_rho = 0.1,
    bayesian = FALSE,
    uid = gsub(x=format(Sys.time(), "%Y%m%d%H%M%OS6"),pattern = "[.]",replacement="")
){
  if (!all(sapply(data[, names(data) != series_column_name], is.numeric))) {
    stop("Non-numeric columns detected in the data frame. Model not constructed. ",
         "Please include only numeric data with each state variable in its own column.")
  }
  if (sd(as.matrix(data[, setdiff(names(data), c(time_column_name, series_column_name))]), na.rm = TRUE) > 1) {
    warning("Model performance may be improved by scaling the data through transformation or relativization. ",
            "Package options include relativization by column maximum (rel_colmax) and min-max normalization (rel_minmax).")
  }
  if (length(initial_parameters) == 1) {
    initial_parameters$dummy_param <- 0
    warning("User-defined model includes only a single parameter, which causes issues with Zygote.jl (Julia's automatic differentiation library). ",
            "Adding 'dummy_param = 0' to initial_parameters so ComponentArrays.jl through Zygote.jl can construct a proper vector. ",
            "This will not affect the model.")
  }
  model_type <- ifelse(bayesian,"BayesianUDE","MultiCustomDerivatives")

  if(is.character(derivs)) {
    JuliaCall::julia_eval(paste0('include("', derivs, '")'))
    JuliaCall::julia_eval("f_julia = derivs")
  }
  else{
    translated_function <- R_to_Julia(derivs)
    JuliaCall::julia_eval(paste("f_julia = ", translated_function))
  }

  JuliaCall::julia_assign(paste0("p_julia_",uid),initial_parameters)
  JuliaCall::julia_eval(paste0("p_julia_",uid," = NamedTuple(p_julia_",uid,")"), need_return = "Julia")
  JuliaCall::julia_assign(paste0("data_julia_",uid),convert_column_types(data))
  JuliaCall::julia_assign(paste0("inputs_julia_",uid),neural_network_inputs)
  JuliaCall::julia_assign(paste0("outputs_julia_",uid),neural_network_outputs)
  JuliaCall::julia_assign(paste0("hidden_units_julia_",uid),hidden_units)

  JuliaCall::julia_eval(paste0("deriv_",uid,", parameters_",uid," = build_multi_custom_derivs_function_R(f_julia,p_julia_",uid,",inputs_julia_",uid,",hidden_units_julia_",uid,",outputs_julia_",uid,")"))

  if(is.null(covariates)){
    JuliaCall::julia_eval(paste0("julia_model_",uid,"=",model_type,
                                 "(data_julia_",uid,",deriv_",uid,",parameters_",uid,",time_column_name=\"",time_column_name,"\"",
                                 ",series_column_name=\"",series_column_name,"\"",
                                 ",proc_weight=",proc_weight,
                                 ",obs_weight=",obs_weight,
                                 ",reg_weight=",reg_weight,
                                 ",reg_type=\"",reg_type,"\"",
                                 ",l=",extrap_l,
                                 ",extrap_rho=",extrap_rho,")"),
                          need_return = "Julia")
  }else{
    JuliaCall::julia_assign(paste0("covariates_julia_",uid),convert_column_types(covariates))
    JuliaCall::julia_eval(paste0("julia_model_",uid,"=",model_type,
                                 "(data_julia_",uid,",covariates_julia_",uid,",deriv_",uid,",parameters_",uid,",time_column_name=\"",time_column_name,"\"",
                                 ",series_column_name=\"",series_column_name,"\"",
                                 ",proc_weight=",proc_weight,
                                 ",obs_weight=",obs_weight,
                                 ",reg_weight=",reg_weight,
                                 ",reg_type=\"",reg_type,"\"",
                                 ",l=",extrap_l,
                                 ",extrap_rho=",extrap_rho,")"),
                          need_return = "Julia")
  }
  return(paste0("julia_model_",uid))
}

#' Define a custom derivatives model with no neural network
#'
#' `ODE_model()` constructs an ordinary differential equation (ODE) model. It
#' does not train a neural network and can be used as a null model.
#'
#' @param data A wide-format data frame of observed state variables over time.
#' Each state variable should be in its own column and all columns must be numeric.
#' Do not include extraneous columns or metadata (e.g., species names, functional groups, or site identifiers),
#' because all columns besides time will be interpreted as state variables.
#' @param derivs A user-defined function of the form `derivs(u,p,t)` where
#' `u` stores the value of the state variables, `p` stores the model parameters,
#' and `t` is time. The function should save each ODE to `du[i]`,
#' where `i` is an index for each time derivative.
#' @param initial_parameters A named list containing the model parameters stored
#' in `p`.
#' @param covariates A data frame of observed covariates (e.g., environmental
#' conditions) over time. This data frame must have the same column
#' name for time as the primary dataset, but the time points do not need to
#' match because the values of the covariates between time points included in
#' the data frame `covariates` are interpolated using a linear spline. Optional.
#' @param time_column_name The column in `data` and `covariates` that contains
#' the time data, indicating when the observations were made.
#' @param proc_weight Weight of the process error term \eqn{\nu_t} in the loss
#' function. The process weight controls how closely the model predictions
#' match the state estimates \eqn{\hat{u}_t}.
#' @param obs_weight Weight of the observation error term \eqn{\epsilon_t} in the loss
#' function. The observation weight controls how closely the state estimates
#' \eqn{\hat{u}_t} match the observations \eqn{y_t}. Smaller values of the observation weight
#' correspond to datasets with larger amounts of observation error and vice versa.
#' @param extrap_l Extrapolation length scale parameter for forecasting. `extrap_l` controls
#' how quickly correlations decay with distance between points (i.e., how wiggly the function is).
#' Small values lead to fast decay and the extrapolation reverts to the prior mean
#' quickly beyond the observed data. Large values lead to slow decay and the extrapolation
#' stays similar to the last trend for a longer period.
#' @param extrap_rho Extrapolation marginal SD parameter for forecasting.
#' `extrap_rho` controls the magnitude of the extrapolation. Small values lead to
#' narrow confidence intervals, large values lead to wide confidence intervals.
#' @param bayesian Logical (`TRUE` or `FALSE`) for whether or not the UDE is a
#' Bayesian UDE.
#' @param uid A timestamp string that serves as a unique identifier to save the
#' model into Julia. It is not recommended to modify this parameter.
#'
#' @return An untrained ODE model containing all the defined parameters.
#' @export
#'
#' @examples
#' print("test")
ODE_model <- function(
    data,
    derivs,
    initial_parameters,
    covariates = NULL,
    time_column_name = "time",
    proc_weight = 1.0,
    obs_weight = 1.0,
    extrap_l = 10^3,
    extrap_rho = 0.1,
    bayesian = FALSE,
    uid = gsub(x=format(Sys.time(), "%Y%m%d%H%M%OS6"),pattern = "[.]",replacement="")
){
  if (!all(sapply(data, is.numeric))) {
    stop("Non-numeric columns detected in the data frame. Model not constructed. ",
         "Please include only numeric data with each state variable in its own column.")
  }
  if (sd(as.matrix(data[, setdiff(names(data), time_column_name)]), na.rm = TRUE) > 1) {
    warning("Model performance may be improved by scaling the data through transformation or relativization. ",
            "Package options include relativization by column maximum (rel_colmax) and min-max normalization (rel_minmax).")
  }
  if (length(initial_parameters) == 1) {
    initial_parameters$dummy_param <- 0
    warning("User-defined model includes only a single parameter, which causes issues with Zygote.jl (Julia's automatic differentiation library). ",
            "Adding 'dummy_param = 0' to initial_parameters so ComponentArrays.jl through Zygote.jl can construct a proper vector. ",
            "This will not affect the model.")
  }
  model_type <- ifelse(bayesian,"BayesianUDE","CustomDerivatives")

  if(is.character(derivs)) {
    JuliaCall::julia_eval(paste0('include("', derivs, '")'))
    JuliaCall::julia_eval("f_julia = derivs")
  }
  else{
    translated_function <- R_to_Julia(derivs)
    JuliaCall::julia_eval(paste("f_julia = ", translated_function))
  }

  JuliaCall::julia_assign(paste0("p_julia_",uid),initial_parameters)
  JuliaCall::julia_eval(paste0("p_julia_",uid," = NamedTuple(p_julia_",uid,")"), need_return = "Julia")
  JuliaCall::julia_assign(paste0("data_julia_",uid),convert_column_types(data))

  julia_model <- JuliaCall::julia_eval(paste0("deriv_",uid,", parameters_",uid," = build_custom_ode(f_julia,p_julia_",uid,")"))

  if(is.null(covariates)){
    JuliaCall::julia_eval(paste0("julia_model_",uid,"=",model_type,
                                 "(data_julia_",uid,",deriv_",uid,",parameters_",uid,",time_column_name=\"",time_column_name,"\"",
                                 ",proc_weight=",proc_weight,
                                 ",obs_weight=",obs_weight,
                                 ",l=",extrap_l,
                                 ",extrap_rho=",extrap_rho,")"),
                          need_return = "Julia")
  }else{
    JuliaCall::julia_assign(paste0("covariates_julia_",uid),convert_column_types(covariates))
    JuliaCall::julia_eval(paste0("julia_model_",uid,"=",model_type,
                                 "(data_julia_",uid,",covariates_julia_",uid,",deriv_",uid,",parameters_",uid,",time_column_name=\"",time_column_name,"\"",
                                 ",proc_weight=",proc_weight,
                                 ",obs_weight=",obs_weight,
                                 ",l=",extrap_l,
                                 ",extrap_rho=",extrap_rho,")"),
                          need_return = "Julia")
  }
  return(paste0("julia_model_",uid))
}
