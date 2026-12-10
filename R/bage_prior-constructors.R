
## User-visible constructors --------------------------------------------------

## HAS_TESTS
#' Autoregressive Prior
#'
#' Use an autoregressive process to model
#' a main effect, or use multiple autoregressive
#' processes to model an interaction.
#' Typically used with time effects or with
#' interactions that involve time.
#'
#' If `AR()` is used with an interaction, then
#' separate AR processes are constructed along
#' the 'along' variable, within each combination of the
#' 'by' variables.
#'
#' By default, the autoregressive processes
#' have order 2. Alternative choices can be
#' specified through the `n_coef` argument.
#' 
#' Argument `s` controls the amount of variation.
#' Smaller values for `s` tend to shrink the series towards zero.
#'
#' @section Mathematical details:
#'
#' When `AR()` is used with a main effect,
#'
#' \deqn{\beta_j = \phi_1 \beta_{j-1} + \cdots + \phi_{\mathtt{n\_coef}} \beta_{j-\mathtt{n\_coef}} + \epsilon_j}
#' \deqn{\epsilon_j \sim \text{N}(0, \omega^2),}
#'
#' and when it is used with an interaction,
#'
#' \deqn{\beta_{u,v} = \phi_1 \beta_{u,v-1} + \cdots + \phi_{\mathtt{n\_coef}} \beta_{u,v-\mathtt{n\_coef}} + \epsilon_{u,v}}
#' \deqn{\epsilon_{u,v} \sim \text{N}(0, \omega^2),}
#' 
#' where
#' - \eqn{\pmb{\beta}} is the main effect or interaction;
#' - \eqn{j} denotes position within the main effect;
#' - \eqn{u} denotes position within the 'by' variable(s) of the interaction; and
#' - \eqn{v} denotes position within the 'along' variable of the interaction.
#'
#' Internally, `AR()` derives a value for \eqn{\omega} that
#' gives every element of \eqn{\beta} a marginal
#' variance of \eqn{\tau^2}. Parameter \eqn{\tau}
#' has a half-normal prior
#'
#' \deqn{\tau \sim \text{N}^+(0, \mathtt{s}^2).}
#'
#' The AR coefficients \eqn{\phi_1, \cdots, \phi_{\mathtt{n\_coef}}}
#' are derived from partial autocorrelations
#' \eqn{r_1, \cdots, r_{\mathtt{n\_coef}}} (with \eqn{r_1 = \phi_1} when \eqn{\mathtt{n\_coef} = 1}).
#' Partial autocorrelation \eqn{r_k} is the correlation
#' between values \eqn{k} steps apart, after removing
#' the effect of the values in between.
#' Any set of partial autocorrelations between
#' \eqn{-1} and \eqn{1} gives a stationary AR process,
#' and every stationary AR process has exactly one such set.
#' Each partial autocorrelation has prior
#'
#' \deqn{\frac{r_k + 1}{2} \sim \text{Beta}(\mathtt{shape1}, \mathtt{shape2}).}
#'
#' Function [components()] reports the AR coefficients
#' \eqn{\phi_k}, not the partial autocorrelations.
#'
#' @section Constraints:
#'
#' With some combinations of terms and priors, the values of
#' the intercept, main effects, and interactions
#' are only weakly identified.
#' This weak identifiability is
#' typically harmless. However, in some applications, such as
#' when trying to obtain interpretable values
#' for main effects and interactions, it can be helpful to increase
#' identifiability through the use of constraints, specified through the
#' `con` argument.
#'
#' Current options for `con` are:
#'
#' - `"none"` No constraints. The default.
#' - `"by"` Only used in interaction terms that include 'along' and
#'   'by' dimensions. Within each value of the 'along'
#'   dimension, terms across each 'by' dimension are constrained
#'   to sum to 0. When the term is the sum of two series, such as a
#'   random walk and a seasonal effect, or a random walk and an AR
#'   series, each series sums to zero as well.
#' 
#' @param n_coef Number of lagged terms in the
#' model, ie the order of the model. Default is `2`.
#' @param s Scale for the prior for the marginal standard deviation
#' of the AR process. Default is `1`. Must be positive.
#' @param shape1,shape2 Parameters for beta-distribution prior
#' for partial autocorrelations. Defaults are `5` and `5`.
#' Must be positive.
#' @param along Name of the variable to be used
#' as the 'along' variable. Only used with
#' interactions.
#' @param con Constraints on parameters.
#' Current choices are `"none"` and `"by"`.
#' Default is `"none"`. See below for details.
#'
#' @returns An object of class `"bage_prior_ar"`.
#'
#' @seealso
#' - [AR1()] Special case of `AR()`. Can be more
#'   numerically stable than higher-order models.
#' - [Lin_AR()], [Lin_AR1()] Line with AR errors
#' - [RW2_AR()], [RW2_AR1()] RW2 with AR errors
#' - [priors] Overview of priors implemented in \pkg{bage}
#' - [set_prior()] Specify prior for intercept,
#'   main effect, or interaction
#' - [Mathematical Details](https://bayesiandemography.github.io/bage/articles/vig02_math.html)
#'   vignette
#' 
#' @references
#' - `AR()` is based on the TMB function
#' [ARk](http://kaskr.github.io/adcomp/classdensity_1_1ARk__t.html#details)
#'
#' @examples
#' AR(n_coef = 3)
#' AR(n_coef = 3, s = 2.4)
#' AR(along = "cohort")
#' @export
AR <- function(n_coef = 2,
               s = 1,
               shape1 = 5,
               shape2 = 5,
               along = NULL,
               con = c("none", "by")) {
  check_n(n = n_coef, nm_n = "n_coef")
  check_scale(s, nm_x = "s", zero_ok = FALSE)
  check_scale(shape1, nm_x = "shape1", zero_ok = FALSE)
  check_scale(shape2, nm_x = "shape2", zero_ok = FALSE)
  n_coef <- as.integer(n_coef)
  scale <- as.double(s)
  shape1 <- as.double(shape1)
  shape2 <- as.double(shape2)
  if (!is.null(along))
    check_string(x = along, nm_x = "along")
  con <- match.arg(con)
  new_bage_prior_ar(n_coef = n_coef,
                    shape1 = shape1,
                    shape2 = shape2,
                    min = -1,
                    max = 1,
                    scale = scale,
                    along = along,
                    con = con,
                    nm = "AR")
}


## HAS_TESTS
#' Autoregressive Prior of Order 1
#'
#' Use an autoregressive process
#' of order 1 to model
#' a main effect, or use multiple AR1
#' processes to model an interaction.
#' Typically used with time effects or with
#' interactions that involve time.
#'
#' If `AR1()` is used with an interaction,
#' separate AR processes are constructed along
#' the 'along' variable, within each combination of the
#' 'by' variables.
#'
#' Arguments `min` and `max` can be used to specify
#' the permissible range for autocorrelation.
#'
#' Argument `s` controls the amount of variation.
#' Smaller values for `s` tend to shrink the series towards zero.
#'
#' @section Mathematical details:
#'
#' When `AR1()` is used with a main effect,
#'
#' \deqn{\beta_j = \phi \beta_{j-1} + \epsilon_j}
#' \deqn{\epsilon_j \sim \text{N}(0, \omega^2),}
#'
#' and when it is used with an interaction,
#'
#' \deqn{\beta_{u,v} = \phi \beta_{u,v-1} + \epsilon_{u,v}}
#' \deqn{\epsilon_{u,v} \sim \text{N}(0, \omega^2),}
#' 
#' where
#' - \eqn{\pmb{\beta}} is the main effect or interaction;
#' - \eqn{j} denotes position within the main effect;
#' - \eqn{u} denotes position within the 'by' variable(s) of the interaction; and
#' - \eqn{v} denotes position within the 'along' variable of the interaction.
#'
#' Internally, `AR1()` derives a value for \eqn{\omega} that
#' gives every element of \eqn{\beta} a marginal
#' variance of \eqn{\tau^2}. Parameter \eqn{\tau}
#' has a half-normal prior
#' \deqn{\tau \sim \text{N}^+(0, \mathtt{s}^2),}
#' where `s` is provided by the user.
#' 
#' Coefficient \eqn{\phi} is constrained
#' to lie strictly between `min` and `max`.
#' Its prior distribution is
#' 
#' \deqn{\phi = (\mathtt{max} - \mathtt{min}) \phi' + \mathtt{min}}
#' 
#' where
#' 
#' \deqn{\phi' \sim \text{Beta}(\mathtt{shape1}, \mathtt{shape2}).}
#'
#' @inheritSection AR Constraints
#' 
#' @inheritParams AR
#' @param s Scale for the prior for the marginal standard deviation
#' of the AR process. Default is `1`. Must be positive.
#' @param shape1,shape2 Parameters for beta-distribution prior
#' for the AR coefficient. Defaults are `5` and `5`.
#' Must be positive.
#' @param min,max Minimum and maximum values
#' for autocorrelation coefficient.
#' Defaults are `0.8` and `0.98`.
#' Must lie between `-1` and `1`.
#' The coefficient lies strictly between these values.
#'
#' @returns An object of class `"bage_prior_ar"`.
#'
#' @seealso
#' - [AR()] Generalization of `AR1()`
#' - [Lin_AR()], [Lin_AR1()] Line with AR errors
#' - [RW2_AR()], [RW2_AR1()] RW2 with AR errors
#' - [priors] Overview of priors implemented in \pkg{bage}
#' - [set_prior()] Specify prior for intercept,
#'   main effect, or interaction
#' - [Mathematical Details](https://bayesiandemography.github.io/bage/articles/vig02_math.html)
#'   vignette
#' 
#' @references
#' - `AR1()` is based on the TMB function
#' [AR1](http://kaskr.github.io/adcomp/classdensity_1_1AR1__t.html#details)
#' - The defaults for `min` and `max` are based on the
#'   defaults for `forecast::ets()`.
#'
#' @examples
#' AR1()
#' AR1(min = 0, max = 0.95, s = 2.4)
#' AR1(along = "cohort")
#' @export
AR1 <- function(s = 1,
                shape1 = 5,
                shape2 = 5,
                min = 0.8,
                max = 0.98,
                along = NULL,
                con = c("none", "by")) {
  check_scale(s, nm_x = "s", zero_ok = FALSE)
  check_scale(shape1, nm_x = "shape1", zero_ok = FALSE)
  check_scale(shape2, nm_x = "shape2", zero_ok = FALSE)
  check_min_max_ar(min = min, max = max)
  scale <- as.double(s)
  shape1 <- as.double(shape1)
  shape2 <- as.double(shape2)
  min <- as.double(min)
  max <- as.double(max)
  if (!is.null(along))
    check_string(x = along, nm_x = "along")
  con <- match.arg(con)
  new_bage_prior_ar(n_coef = 1L,
                    scale = scale,
                    shape1 = shape1,
                    shape2 = shape2,
                    min = min,
                    max = max,
                    along = along,
                    con = con,
                    nm = "AR1")
}


## HAS_TESTS
#' Damped Random Walk Prior
#'
#' Use a damped random walk as a model for
#' a main effect, or use multiple damped random walks
#' as a model for an interaction.
#' Typically used with terms that involve time,
#' particularly in forecasts.
#' Damping often improves forecast accuracy.
#'
#' If `DRW()` is used with an interaction,
#' a separate damped random walk is constructed
#' within each combination of the
#' 'by' variables.
#'
#' Arguments `min` and `max` can be used to control
#' the amount of damping that occurs.
#'
#' Argument `s` controls the size of innovations.
#' Smaller values for `s` tend to produce smoother series.
#'
#' Argument `sd` controls variance in
#' initial values. Setting `sd` to `0` fixes initial
#' values at 0.
#' 
#' @section Mathematical details:
#'
#' When `DRW()` is used with a main effect,
#'
#' \deqn{\beta_1 \sim \text{N}(0, \mathtt{sd}^2)}
#' \deqn{\beta_j \sim \text{N}(\phi \beta_{j-1}, \tau^2), \quad j > 1}
#'
#' and when it is used with an interaction,
#'
#' \deqn{\beta_{u,1} \sim \text{N}(0, \mathtt{sd}^2)}
#' \deqn{\beta_{u,v} \sim \text{N}(\phi \beta_{u,v-1}, \tau^2), \quad v > 1}
#' 
#' where
#' - \eqn{\pmb{\beta}} is the main effect or interaction;
#' - \eqn{\phi} is the damping coefficient;
#' - \eqn{j} denotes position within the main effect;
#' - \eqn{u} denotes position within the 'by' variable(s) of the interaction; and
#' - \eqn{v} denotes position within the 'along' variable of the interaction.
#'
#' Coefficient \eqn{\phi} is constrained
#' to lie strictly between `min` and `max`.
#' Its prior distribution is
#' 
#' \deqn{\phi = (\mathtt{max} - \mathtt{min}) \phi' + \mathtt{min}}
#' 
#' where
#' 
#' \deqn{\phi' \sim \text{Beta}(\mathtt{shape1}, \mathtt{shape2}).}
#' 
#' Standard deviation \eqn{\tau}
#' has a half-normal prior
#' \deqn{\tau \sim \text{N}^+(0, \mathtt{s}^2),}
#' where `s` is provided by the user.
#'
#' `DRW()` has the same basic structure as [AR1()]. However,
#' in `DRW()`, \eqn{\tau} controls the variance of the innovations,
#' but in [AR1()] \eqn{\tau} controls the marginal
#' variance of each \eqn{\beta_j} or \eqn{\beta_{u,v}}.
#'
#' @inheritSection RW t-distributed innovations
#'
#' @inheritSection AR Constraints
#' 
#' @inheritParams AR
#' @inheritParams RW
#' @param s Scale for the prior for the innovations.
#' Default is `1`. Must be positive.
#' @param sd Standard deviation
#' of initial value. Default is `1`.
#' Can be `0`.
#' @param shape1,shape2 Parameters for beta-distribution prior
#' for damping coefficient. Defaults are `5` and `5`.
#' Must be positive.
#' @param min,max Minimum and maximum values
#' for damping coefficient.
#' Defaults are `0.8` and `0.98`.
#' Must lie between `-1` and `1`.
#' The coefficient lies strictly between these values.
#'
#' @returns An object of class `"bage_prior_drwrandom"`
#' or `"bage_prior_drwzero"`.
#'
#' @seealso
#' - [DRW2()] Damped second-order random walk
#' - [RW()] Random walk, without damping
#' - [RW2()] Second-order random walk, without damping
#' - [RW_Seas()] Random walk with seasonal effect
#' - [AR()] Autoregressive with order k
#' - [AR1()] Autoregressive with order 1
#' - [Sp()] Smoothing via splines
#' - [SVD()] Smoothing over age using singular value decomposition
#' - [priors] Overview of priors implemented in \pkg{bage}
#' - [set_prior()] Specify prior for intercept,
#'   main effect, or interaction
#' - [Mathematical Details](https://bayesiandemography.github.io/bage/articles/vig02_math.html)
#'   vignette
#'
#' @examples
#' DRW()
#' DRW(min = 0, max = 0.95)
#' DRW(sd = 0)
#'
#' ## t-distributed innovations
#' DRW(df = 4)
#' @export
DRW <- function(s = 1,
                sd = 1,
                shape1 = 5,
                shape2 = 5,
                min = 0.8,
                max = 0.98,
                along = NULL,
                con = c("none", "by"),
                df = NULL) {
  check_scale(s, nm_x = "s", zero_ok = FALSE)
  check_scale(sd, nm_x = "sd", zero_ok = TRUE)
  check_scale(shape1, nm_x = "shape1", zero_ok = FALSE)
  check_scale(shape2, nm_x = "shape2", zero_ok = FALSE)
  check_min_max_ar(min = min, max = max)
  check_df(df, nm_x = "df")
  scale <- as.double(s)
  sd <- as.double(sd)
  shape1 <- as.double(shape1)
  shape2 <- as.double(shape2)
  if (!is.null(df))
    df <- as.double(df)
  if (!is.null(along))
    check_string(along, nm_x = "along")
  con <- match.arg(con)
  if (sd > 0)
    new_bage_prior_drwrandom(scale = scale,
                             sd = sd,
                             shape1 = shape1,
                             shape2 = shape2,
                             min = min,
                             max = max,
                             along = along,
                             con = con,
                             df = df)
  else
    new_bage_prior_drwzero(scale = scale,
                           shape1 = shape1,
                           shape2 = shape2,
                           min = min,
                           max = max,
                           along = along,
                           con = con,
                           df = df)
}


## HAS_TESTS
#' Damped Second-Order Random Walk Prior
#'
#' Use a damped second-order random walk as a model for
#' a main effect, or use multiple second-order random walks
#' as a model for an interaction.
#' A damped second-order random walk is
#' a random walk with drift where the
#' drift term varies, with a tendency to
#' converge on zero.
#' It is typically
#' used with terms that involve time,
#' where there are sustained
#' trends upward or downward.
#' Damping often improves forecast accuracy.
#'
#' If `DRW2()` is used with an interaction,
#' a separate damped second-order random walk is constructed
#' within each combination of the
#' 'by' variables.
#'
#' Arguments `min` and `max` can be used to control
#' the amount of damping that occurs.
#'
#' Argument `s` controls the size of innovations.
#' Smaller values for `s` tend to give smoother series.
#'
#' Argument `sd` controls variance in
#' initial values. Setting `sd` to `0` fixes
#' initial values at `0`.
#'
#' Argument `sd_slope` controls variance in the
#' initial slope.
#'
#' @section Mathematical details:
#'
#' When `DRW2()` is used with a main effect,
#'
#' \deqn{\beta_1 \sim \text{N}(0, \mathtt{sd}^2)}
#' \deqn{\beta_2 \sim \text{N}(\beta_1, \mathtt{sd\_slope}^2)} 
#' \deqn{\beta_j \sim \text{N}(\beta_{j-1} + \phi (\beta_{j-1} - \beta_{j-2}), \tau^2), \quad j = 3, \cdots, J}
#'
#' and when it is used with an interaction,
#'
#' \deqn{\beta_{u,1} \sim \text{N}(0, \mathtt{sd}^2)} 
#' \deqn{\beta_{u,2} \sim \text{N}(\beta_{u,1}, \mathtt{sd\_slope}^2)} 
#' \deqn{\beta_{u,v} \sim \text{N}(\beta_{u,v-1} + \phi (\beta_{u,v-1} - \beta_{u,v-2}), \tau^2), \quad v = 3, \cdots, V}
#' 
#' where
#' - \eqn{\pmb{\beta}} is the main effect or interaction;
#' - \eqn{\phi} is the damping coefficient;
#' - \eqn{j} denotes position within the main effect;
#' - \eqn{u} denotes position within the 'by' variable(s) of the interaction; and
#' - \eqn{v} denotes position within the 'along' variable of the interaction.
#'
#' Coefficient \eqn{\phi} is constrained
#' to lie strictly between `min` and `max`.
#' Its prior distribution is
#' 
#' \deqn{\phi = (\mathtt{max} - \mathtt{min}) \phi' + \mathtt{min}}
#' 
#' where
#' 
#' \deqn{\phi' \sim \text{Beta}(\mathtt{shape1}, \mathtt{shape2}).}
#' 
#' Standard deviation \eqn{\tau}
#' has a half-normal prior
#' \deqn{\tau \sim \text{N}^+(0, \mathtt{s}^2),}
#' where `s` is provided by the user.
#'
#' @inheritSection RW t-distributed innovations
#'
#' @inheritSection AR Constraints
#' 
#' @inheritParams AR
#' @inheritParams RW
#' @param s Scale for the prior for the innovations.
#' Default is `1`. Must be positive.
#' @param sd Standard deviation
#' of initial value. Default is `1`. Can be `0`.
#' @param sd_slope Standard deviation
#' of initial slope. Default is `1`.
#' Must be positive.
#' @param shape1,shape2 Parameters for beta-distribution prior
#' for damping coefficient. Defaults are `5` and `5`.
#' Must be positive.
#' @param min,max Minimum and maximum values
#' for damping coefficient.
#' Defaults are `0.8` and `0.98`.
#' Must lie between `-1` and `1`.
#' The coefficient lies strictly between these values.
#'
#' @returns An object of class `"bage_prior_drw2random"`
#' or `"bage_prior_drw2zero"`.
#'
#' @seealso
#' - [DRW()] Damped first-order random walk
#' - [RW2()] Second-order random walk, without damping
#' - [RW2_Seas()] Second order random walk with seasonal effect
#' - [AR()] Autoregressive with order k
#' - [AR1()] Autoregressive with order 1
#' - [Sp()] Smoothing via splines
#' - [SVD()] Smoothing over age via singular value decomposition
#' - [priors] Overview of priors implemented in \pkg{bage}
#' - [set_prior()] Specify prior for intercept,
#'   main effect, or interaction
#' - [Mathematical Details](https://bayesiandemography.github.io/bage/articles/vig02_math.html)
#'   vignette
#'
#' @examples
#' DRW2()
#' DRW2(s = 0.5)
#' DRW2(min = 0, max = 0.95)
#'
#' ## t-distributed innovations
#' DRW2(df = 4)
#' @export
DRW2 <- function(s = 1,
                 sd = 1,
                 sd_slope = 1,
                 shape1 = 5,
                 shape2 = 5,
                 min = 0.8,
                 max = 0.98,
                 along = NULL,
                 con = c("none", "by"),
                 df = NULL) {
  check_scale(s, nm_x = "s", zero_ok = FALSE)
  check_scale(sd, nm_x = "sd", zero_ok = TRUE)
  check_scale(sd_slope, nm_x = "sd_slope", zero_ok = FALSE)
  check_scale(shape1, nm_x = "shape1", zero_ok = FALSE)
  check_scale(shape2, nm_x = "shape2", zero_ok = FALSE)
  check_min_max_ar(min = min, max = max)
  check_df(df, nm_x = "df")
  if (!is.null(along))
    check_string(along, nm_x = "along")
  con <- match.arg(con)
  scale <- as.double(s)
  sd <- as.double(sd)
  sd_slope <- as.double(sd_slope)
  shape1 <- as.double(shape1)
  shape2 <- as.double(shape2)
  if (!is.null(df))
    df <- as.double(df)
  if (sd > 0)
    new_bage_prior_drw2random(scale = scale,
                              sd = sd,
                              sd_slope = sd_slope,
                              shape1 = shape1,
                              shape2 = shape2,
                              min = min,
                              max = max,
                              along = along,
                              con = con,
                              df = df)
  else
    new_bage_prior_drw2zero(scale = scale,
                            sd_slope = sd_slope,
                            shape1 = shape1,
                            shape2 = shape2,
                            min = min,
                            max = max,
                            along = along,
                            con = con,
                            df = df)
}


## HAS_TESTS
#' Known Prior
#'
#' Treat an intercept, a main effect, or an interaction
#' as fixed and known.
#'
#' @param values A numeric vector
#'
#' @returns An object of class `"bage_prior_known"`.
#'
#' @seealso
#' - [NFix()] Prior where level unknown, but variability known.
#' - [priors] Overview of priors implemented in \pkg{bage}
#' - [set_prior()] Specify prior for intercept,
#'   main effect, or interaction
#' - [Mathematical Details](https://bayesiandemography.github.io/bage/articles/vig02_math.html)
#'   vignette
#'
#' @examples
#' Known(-2.3)
#' Known(c(0.1, 2, -0.11))
#' @export
Known <- function(values) {
  check_numeric(x = values, nm_x = "values")
  values <- as.double(values)
  new_bage_prior_known(values = values)
}


## HAS_TESTS
#' Linear Prior with Independent Normal Errors
#'
#' Use a line or lines with independent
#' normal errors to model a main effect
#' or interaction. Typically used with time.
#'
#' If `Lin()` is used with an interaction,
#' then separate lines are constructed along 
#' the 'along' variable, within each combination
#' of the 'by' variables.
#' 
#' Argument `s` controls the size of the errors.
#' Smaller values give smoother estimates.
#' `s` can be zero, in which case errors are zero,
#' and all values lie exactly on straight lines.
#' This is clearly a simplification, but it allows
#' the prior to be used with very large
#' interactions.
#' 
#' Argument `sd_slope` controls the size of the slopes of
#' the lines. Larger values can give more steeply
#' sloped lines.
#' 
#' @section Mathematical details:
#'
#' When `Lin()` is used with a main effect,
#'
#' \deqn{\beta_j = (j - (J+1)/2) \eta + \epsilon_j}
#' \deqn{\eta \sim \text{N}(\mathtt{mean\_slope}, \mathtt{sd\_slope}^2)}
#' \deqn{\epsilon_j \sim \text{N}(0, \tau^2),}
#' 
#' and when it is used with an interaction,
#'
#' \deqn{\beta_{u,v} = (v - (V + 1)/2) \eta_u + \epsilon_{u,v}}
#' \deqn{\eta_u \sim \text{N}(\mathtt{mean\_slope}, \mathtt{sd\_slope}^2)}
#' \deqn{\epsilon_{u,v} \sim \text{N}(0, \tau^2),}
#' 
#' where
#' - \eqn{\pmb{\beta}} is the main effect or interaction;
#' - \eqn{j} denotes position within the main effect;
#' - \eqn{v} denotes position within the 'along' variable of the interaction; and
#' - \eqn{u} denotes position within the 'by' variable(s) of the interaction.
#' 
#' Parameter \eqn{\tau} has a half-normal prior
#' \deqn{\tau \sim \text{N}^+(0, \mathtt{s}^2).}
#'
#' When \eqn{\mathtt{s} = 0}, the model reduces to
#'
#' \deqn{\beta_j = (j - (J+1)/2) \eta}
#' \deqn{\eta \sim \text{N}(\mathtt{mean\_slope}, \mathtt{sd\_slope}^2)}
#'
#' or
#'
#' \deqn{\beta_{u,v} = (v - (V + 1)/2) \eta_u}
#' \deqn{\eta_u \sim \text{N}(\mathtt{mean\_slope}, \mathtt{sd\_slope}^2)}.
#'
#' @inheritSection AR Constraints
#'
#' @inheritParams AR
#' @param s Scale for the prior for the errors.
#' Default is `1`. Can be `0`.
#' @param mean_slope Mean in prior for slope
#' of line. Default is 0.
#' @param sd_slope Standard deviation in prior for slope
#' of line. Default is 1. Must be positive.
#'
#' @returns An object of class `"bage_prior_lin"`.
#'
#' @seealso
#' - [Lin_AR()] Linear with AR errors
#' - [Lin_AR1()] Linear with AR1 errors
#' - [RW2()] Second-order random walk
#' - [priors] Overview of priors implemented in \pkg{bage}
#' - [set_prior()] Specify prior for intercept,
#'   main effect, or interaction
#' - [Mathematical Details](https://bayesiandemography.github.io/bage/articles/vig02_math.html)
#'   vignette
#'
#' @examples
#' Lin()
#' Lin(s = 0.5, sd_slope = 2)
#' Lin(s = 0)
#' Lin(along = "cohort")
#' @export
Lin <- function(s = 1,
                mean_slope = 0,
                sd_slope = 1,
                along = NULL,
                con = c("none", "by")) {
  check_scale(s, nm_x = "s", zero_ok = TRUE)
  check_number(mean_slope, nm_x = "mean_slope")
  check_scale(sd_slope, nm_x = "sd_slope", zero_ok = FALSE)
  if (!is.null(along))
    check_string(x = along, nm_x = "along")
  con <- match.arg(con)
  scale <- as.double(s)
  mean_slope <- as.double(mean_slope)
  sd_slope <- as.double(sd_slope)
  if (isTRUE(all.equal(scale, 0)))
    new_bage_prior_linex(mean_slope,
                         sd_slope = sd_slope,
                         along = along,
                         con = con)
  else
    new_bage_prior_lin(scale = scale,
                       mean_slope,
                       sd_slope = sd_slope,
                       along = along,
                       con = con)
}


## HAS_TESTS
#' Linear Prior with Autoregressive Errors
#'
#' Use a line or lines with autoregressive
#' errors to model a main effect
#' or interaction. Typically used with time.
#'
#' If `Lin_AR()` is used with an interaction,
#' separate lines are constructed along 
#' the 'along' variable, within each combination
#' of the 'by' variables.
#'
#' The order of the autoregressive errors is
#' controlled by the `n_coef` argument. The
#' default is 2.
#'
#' The 'along' dimension must have length at least
#' `n_coef + 1`.
#' 
#' Argument `s` controls the amount of variation.
#' Smaller values for `s` tend to shrink the series towards zero.
#'
#' Argument `sd_slope` controls the slopes of
#' the lines. Larger values can give more steeply
#' sloped lines.
#' 
#' @section Mathematical details:
#'
#' When `Lin_AR()` is used with a main effect,
#'
#' \deqn{\beta_j = \alpha_j + \epsilon_j}
#' \deqn{\alpha_j = (j - (J+1)/2) \eta}
#' \deqn{\epsilon_j = \phi_1 \epsilon_{j-1} + \cdots + \phi_{\mathtt{n\_coef}} \epsilon_{j-\mathtt{n\_coef}} + \varepsilon_j}
#' \deqn{\varepsilon_j \sim \text{N}(0, \omega^2),}
#'
#' and when it is used with an interaction,
#'
#' \deqn{\beta_{u,v} = \alpha_{u,v} + \epsilon_{u,v}}
#' \deqn{\alpha_{u,v} = (v - (V + 1)/2) \eta_u}
#' \deqn{\epsilon_{u,v} = \phi_1 \epsilon_{u,v-1} + \cdots + \phi_{\mathtt{n\_coef}} \epsilon_{u,v-\mathtt{n\_coef}} + \varepsilon_{u,v},}
#' \deqn{\varepsilon_{u,v} \sim \text{N}(0, \omega^2).}
#' 
#' where
#' - \eqn{\pmb{\beta}} is the main effect or interaction;
#' - \eqn{j} denotes position within the main effect;
#' - \eqn{u} denotes position within the 'by' variable(s) of the interaction; and
#' - \eqn{v} denotes position within the 'along' variable of the interaction.
#'
#' The slopes have priors
#' \deqn{\eta \sim \text{N}(\mathtt{mean\_slope}, \mathtt{sd\_slope}^2)}
#' and
#' \deqn{\eta_u \sim \text{N}(\mathtt{mean\_slope}, \mathtt{sd\_slope}^2).}
#'
#' Internally, `Lin_AR()` derives a value for \eqn{\omega} that
#' gives \eqn{\epsilon_j} or \eqn{\epsilon_{u,v}} a marginal
#' variance of \eqn{\tau^2}. Parameter \eqn{\tau}
#' has a half-normal prior
#' \deqn{\tau \sim \text{N}^+(0, \mathtt{s}^2).}
#'
#' The AR coefficients \eqn{\phi_1, \cdots, \phi_{\mathtt{n\_coef}}}
#' are derived from partial autocorrelations
#' \eqn{r_1, \cdots, r_{\mathtt{n\_coef}}}.
#' Partial autocorrelation \eqn{r_k} is the correlation
#' between values \eqn{k} steps apart, after removing
#' the effect of the values in between.
#' Any set of partial autocorrelations between
#' \eqn{-1} and \eqn{1} gives a stationary AR process,
#' and every stationary AR process has exactly one such set.
#' Each partial autocorrelation has prior
#'
#' \deqn{\frac{r_k + 1}{2} \sim \text{Beta}(\mathtt{shape1}, \mathtt{shape2}).}
#'
#' Function [components()] reports the AR coefficients
#' \eqn{\phi_k}, not the partial autocorrelations.
#'
#' @inheritSection AR Constraints
#' 
#' @inheritParams AR
#' @param mean_slope Mean in prior for slope
#' of line. Default is 0.
#' @param sd_slope Standard deviation in the prior for
#' the slope of the line. Larger values imply
#' steeper slopes. Default is 1. Must be positive.
#' @param s Scale for the prior for the marginal standard deviation
#' of the AR process. Default is `1`. Must be positive.
#' @param shape1,shape2 Parameters for
#' beta-distribution prior
#' for partial autocorrelations in the AR process.
#' Defaults are `5` and `5`. Must be positive.
#'
#' @returns An object of class `"bage_prior_linar"`.
#'
#' @seealso
#' - [Lin_AR1()] Special case of `Lin_AR()`
#' - [Lin()] Line with independent normal errors
#' - [AR()] AR process with no line
#' - [priors] Overview of priors implemented in \pkg{bage}
#' - [set_prior()] Specify prior for intercept,
#'   main effect, or interaction
#' - [Mathematical Details](https://bayesiandemography.github.io/bage/articles/vig02_math.html)
#'   vignette
#'
#' @examples
#' Lin_AR()
#' Lin_AR(n_coef = 3, s = 0.5, sd_slope = 2)
#' @export
Lin_AR <- function(n_coef = 2,
                   s = 1,
                   shape1 = 5,
                   shape2 = 5,
                   mean_slope = 0,
                   sd_slope = 1,
                   along = NULL,
                   con = c("none", "by")) {
  check_n(n = n_coef, nm_n = "n_coef")
  check_scale(s, nm_x = "s", zero_ok = FALSE)
  check_scale(shape1, nm_x = "shape1", zero_ok = FALSE)
  check_scale(shape2, nm_x = "shape2", zero_ok = FALSE)
  check_number(mean_slope, nm_x = "mean_slope")
  check_scale(sd_slope, nm_x = "sd_slope", zero_ok = FALSE)
  if (!is.null(along))
    check_string(along, nm_x = "along")
  con <- match.arg(con)
  n_coef <- as.integer(n_coef)
  scale <- as.double(s)
  shape1 <- as.double(shape1)
  shape2 <- as.double(shape2)
  mean_slope <- as.double(mean_slope)
  sd_slope <- as.double(sd_slope)
  new_bage_prior_linar(n_coef = n_coef,
                       shape1 = shape1,
                       shape2 = shape2,
                       mean_slope = mean_slope,
                       sd_slope = sd_slope,
                       min = -1,
                       max = 1,
                       scale = scale,
                       along = along,
                       con = con,
                       nm = "Lin_AR")
}


## HAS_TESTS
#' Linear Prior with Autoregressive Errors of Order 1
#'
#' Use a line or lines with AR1
#' errors to model a main effect
#' or interaction. Typically used with time.
#'
#' If `Lin_AR1()` is used with an interaction,
#' separate lines are constructed along 
#' the 'along' variable, within each combination
#' of the 'by' variables.
#'
#' The 'along' dimension must have length at least 2.
#'
#' Arguments `min` and `max` can be used to specify
#' the permissible range for autocorrelation.
#' 
#' Argument `s` controls the amount of variation.
#' Smaller values for `s` tend to shrink the series towards zero.
#'
#' Argument `sd_slope` controls the slopes of
#' the lines. Larger values can give more steeply
#' sloped lines.
#'
#' @section Mathematical details:
#'
#' When `Lin_AR1()` is being used with a main effect,
#'
#' \deqn{\beta_j = \alpha_j + \epsilon_j}
#' \deqn{\alpha_j = (j - (J+1)/2) \eta}
#' \deqn{\epsilon_j = \phi \epsilon_{j-1} + \varepsilon_j}
#' \deqn{\varepsilon_j \sim \text{N}(0, \omega^2),}
#'
#' and when it is used with an interaction,
#'
#' \deqn{\beta_{u,v} = \alpha_{u,v} + \epsilon_{u,v}}
#' \deqn{\alpha_{u,v} = (v - (V + 1)/2) \eta_u}
#' \deqn{\epsilon_{u,v} = \phi \epsilon_{u,v-1} + \varepsilon_{u,v}}
#' \deqn{\varepsilon_{u,v} \sim \text{N}(0, \omega^2),}
#' 
#' where
#' - \eqn{\pmb{\beta}} is the main effect or interaction;
#' - \eqn{j} denotes position within the main effect;
#' - \eqn{u} denotes position within the 'by' variable(s) of the interaction; and
#' - \eqn{v} denotes position within the 'along' variable of the interaction.
#'
#' The slopes have priors
#' \deqn{\eta \sim \text{N}(\mathtt{mean\_slope}, \mathtt{sd\_slope}^2)}
#' and
#' \deqn{\eta_u \sim \text{N}(\mathtt{mean\_slope}, \mathtt{sd\_slope}^2).}
#'
#' Internally, `Lin_AR1()` derives a value for \eqn{\omega} that
#' gives \eqn{\epsilon_j} or \eqn{\epsilon_{u,v}} a marginal
#' variance of \eqn{\tau^2}. Parameter \eqn{\tau}
#' has a half-normal prior
#' \deqn{\tau \sim \text{N}^+(0, \mathtt{s}^2),}
#' where a value for `s` is provided by the user.
#'
#' Coefficient \eqn{\phi} is constrained
#' to lie strictly between `min` and `max`.
#' Its prior distribution is
#' \deqn{\phi = (\mathtt{max} - \mathtt{min}) \phi' + \mathtt{min}}
#' where
#' \deqn{\phi' \sim \text{Beta}(\mathtt{shape1}, \mathtt{shape2}).}
#' 
#' @inheritSection AR Constraints
#'
#' @inheritParams Lin_AR
#' @param shape1,shape2 Parameters for beta-distribution prior
#' for the AR coefficient. Defaults are `5` and `5`.
#' Must be positive.
#' @param min,max Minimum and maximum values
#' for autocorrelation coefficient in the AR process.
#' Defaults are `0.8` and `0.98`.
#' Must lie between `-1` and `1`.
#' The coefficient lies strictly between these values.
#'
#' @returns An object of class `"bage_prior_linar"`.
#'
#' @seealso
#' - [Lin_AR()] Generalization of `Lin_AR1()`
#' - [Lin()] Line with independent normal errors
#' - [AR1()] AR1 process with no line
#' - [priors] Overview of priors implemented in \pkg{bage}
#' - [set_prior()] Specify prior for intercept,
#'   main effect, or interaction
#' - [Mathematical Details](https://bayesiandemography.github.io/bage/articles/vig02_math.html)
#'   vignette
#'
#' @references
#' - The defaults for `min` and `max` are based on the
#'   defaults for `forecast::ets()`.
#'
#' @examples
#' Lin_AR1()
#' Lin_AR1(min = 0, s = 0.5, sd_slope = 2)
#' @export
Lin_AR1 <- function(s = 1,
                    shape1 = 5,
                    shape2 = 5,
                    min = 0.8,
                    max = 0.98,
                    mean_slope = 0,
                    sd_slope = 1,
                    along = NULL,
                    con = c("none", "by")) {
  check_min_max_ar(min = min, max = max)
  check_scale(s, nm_x = "s", zero_ok = FALSE)
  check_scale(shape1, nm_x = "shape1", zero_ok = FALSE)
  check_scale(shape2, nm_x = "shape2", zero_ok = FALSE)
  check_number(mean_slope, nm_x = "mean_slope")
  check_scale(sd_slope, nm_x = "sd_slope", zero_ok = FALSE)
  if (!is.null(along))
    check_string(x = along, nm_x = "along")
  con <- match.arg(con)
  scale <- as.double(s)
  shape1 <- as.double(shape1)
  shape2 <- as.double(shape2)
  min <- as.double(min)
  max <- as.double(max)
  mean_slope <- as.double(mean_slope)
  sd_slope <- as.double(sd_slope)
  new_bage_prior_linar(n_coef = 1L,
                       scale = scale,
                       shape1 = shape1,
                       shape2 = shape2,
                       min = min,
                       max = max,
                       mean_slope = mean_slope,
                       sd_slope = sd_slope,
                       along = along,
                       con = con,
                       nm = "Lin_AR1")
}


## HAS_TESTS
#' Normal Prior
#'
#' Use independent draws from a normal
#' distribution to model a main effect or interaction.
#' Typically used with variables other than
#' age or time, such as region or ethnicity,
#' where there is no natural ordering. 
#'
#' Argument `s` controls the size of errors. Smaller values
#' for `s` tend to give more tightly clustered estimates.
#'
#' @section Mathematical details:
#'
#' \deqn{\beta_j \sim \text{N}(0, \tau^2)}
#'
#' where \eqn{\beta} is the main effect or interaction.
#' 
#' Parameter \eqn{\tau}
#' has a half-normal prior
#' \deqn{\tau \sim \text{N}^+(0, \mathtt{s}^2),}
#' where `s` is provided by the user.
#'
#' @param s Scale for the standard deviation.
#' Default is `1`. Must be positive.
#' 
#' @returns An object of class `"bage_prior_norm"`.
#'
#' @seealso 
#' - [NFix()] Similar to `N()` but standard deviation
#'   parameter is supplied rather than estimated from data
#' - [priors] Overview of priors implemented in \pkg{bage}
#' - [set_prior()] Specify prior for intercept,
#'   main effect, or interaction
#' - [Mathematical Details](https://bayesiandemography.github.io/bage/articles/vig02_math.html)
#'   vignette
#'
#' @examples
#' N()
#' N(s = 0.5)
#' @export
N <- function(s = 1) {
    check_scale(s, nm_x = "s", zero_ok = FALSE) 
    scale <- as.double(s)
    new_bage_prior_norm(scale = scale)
}


## HAS_TESTS
#' Normal Prior with Fixed Variance
#'
#' Normal prior where, in contrast to [N()], the
#' variance is treated as fixed and known. Typically
#' used for main effects or interactions where there
#' are too few elements to reliably estimate variance
#' from the available data.
#'
#' `NFix()` is the default prior for the intercept.
#'
#' @section Mathematical details:
#'
#' \deqn{\beta_j \sim \text{N}(0, \tau^2)}
#'
#' where \eqn{\beta} is the main effect or interaction,
#' and a value for `sd` is supplied by the user.
#'
#' @param sd Standard deviation. Default is `1`.
#' Must be positive.
#'
#' @returns An object of class `"bage_prior_normfixed"`.
#'
#' @seealso 
#' - [N()] Similar to `NFix()`, but standard deviation
#'   parameter is estimated from the data rather
#'   than being fixed in advance
#' - [priors] Overview of priors implemented in \pkg{bage}
#' - [set_prior()] Specify prior for intercept,
#'   main effect, or interaction
#' - [Mathematical Details](https://bayesiandemography.github.io/bage/articles/vig02_math.html)
#'   vignette
#' 
#' @examples
#' NFix()
#' NFix(sd = 10)
#' @export
NFix <- function(sd = 1) {
    check_scale(sd, nm_x = "sd", zero_ok = FALSE) 
    sd <- as.double(sd)
    new_bage_prior_normfixed(sd = sd)
}


## HAS_TESTS
#' Random Walk Prior
#'
#' Use a random walk as a model for
#' a main effect, or use multiple random walks
#' as a model for an interaction.
#' Typically used with terms that involve age or time.
#'
#' If `RW()` is used with an interaction,
#' a separate random walk is constructed
#' within each combination of the
#' 'by' variables.
#'
#' Argument `s` controls the size of innovations.
#' Smaller values for `s` tend to produce smoother series.
#'
#' Argument `sd` controls variance in
#' initial values. Setting `sd` to `0` fixes initial
#' values at 0.
#' 
#' @section Mathematical details:
#'
#' When `RW()` is used with a main effect,
#'
#' \deqn{\beta_1 \sim \text{N}(0, \mathtt{sd}^2)}
#' \deqn{\beta_j \sim \text{N}(\beta_{j-1}, \tau^2), \quad j > 1}
#'
#' and when it is used with an interaction,
#'
#' \deqn{\beta_{u,1} \sim \text{N}(0, \mathtt{sd}^2)}
#' \deqn{\beta_{u,v} \sim \text{N}(\beta_{u,v-1}, \tau^2), \quad v > 1}
#' 
#' where
#' - \eqn{\pmb{\beta}} is the main effect or interaction;
#' - \eqn{j} denotes position within the main effect;
#' - \eqn{v} denotes position within the 'along' variable of the interaction; and
#' - \eqn{u} denotes position within the 'by' variable(s) of the interaction.
#'
#' Parameter \eqn{\tau}
#' has a half-normal prior
#' \deqn{\tau \sim \text{N}^+(0, \mathtt{s}^2),}
#' where `s` is provided by the user.
#'
#' @section t-distributed innovations:
#'
#' By default, innovations in the random walk
#' are normally distributed. Supplying a value for `df`
#' replaces the normal distribution with a t distribution:
#' each term of the form \eqn{\text{N}(m, \tau^2)}
#' in the model for innovations becomes
#' \eqn{\text{t}_{\mathtt{df}}(m, \tau^2)}. Other parts of the
#' model, such as initial values, are unaffected.
#'
#' With t-distributed innovations, most steps in the
#' random walk are similar in size to steps with
#' normal innovations, but occasional steps are much larger.
#' Setting `df` to small values (especially
#' values of 2 or less) can cause
#' [fit()][fit.bage_mod] to fail.
#'
#' When `df` is supplied, \eqn{\tau} is a scale
#' parameter, rather than a standard deviation, and
#' is labelled `"scale"` rather than `"sd"`
#' in the output of [components()][components.bage_mod()].
#' When `df` is greater than 2, the standard deviation
#' of the innovations is
#' \eqn{\tau \sqrt{\mathtt{df} / (\mathtt{df} - 2)}}.
#' Otherwise it is infinite.
#'
#' @inheritSection AR Constraints
#' 
#' @inheritParams AR
#' @param s Scale for the prior for the innovations.
#' Default is `1`. Must be positive.
#' @param sd Standard deviation
#' of initial value. Default is `1`.
#' Can be `0`.
#' @param df Degrees of freedom for innovations.
#' If `NULL` (the default), innovations are
#' normally distributed. If a positive number,
#' possibly `Inf`, innovations have a t distribution
#' with `df` degrees of freedom. See below for details.
#'
#' @returns An object of class `"bage_prior_rwrandom"`
#' or `"bage_prior_rwzero"`.
#'
#' @seealso
#' - [RW_Seas()] Random walk with seasonal effect
#' - [RW2()] Second-order random walk
#' - [AR()] Autoregressive with order k
#' - [AR1()] Autoregressive with order 1
#' - [Sp()] Smoothing via splines
#' - [SVD()] Smoothing over age using singular value decomposition
#' - [priors] Overview of priors implemented in \pkg{bage}
#' - [set_prior()] Specify prior for intercept,
#'   main effect, or interaction
#' - [Mathematical Details](https://bayesiandemography.github.io/bage/articles/vig02_math.html)
#'   vignette
#'
#' @examples
#' RW()
#' RW(s = 0.5)
#' RW(sd = 0)
#' RW(along = "cohort")
#'
#' ## t-distributed innovations
#' RW(df = 4)
#' @export
RW <- function(s = 1,
               sd = 1,
               along = NULL,
               con = c("none", "by"),
               df = NULL) {
  check_scale(s, nm_x = "s", zero_ok = FALSE)
  check_scale(sd, nm_x = "sd", zero_ok = TRUE)
  check_df(df, nm_x = "df")
  scale <- as.double(s)
  sd <- as.double(sd)
  if (!is.null(df))
    df <- as.double(df)
  if (!is.null(along))
    check_string(along, nm_x = "along")
  con <- match.arg(con)
  if (sd > 0)
    new_bage_prior_rwrandom(scale = scale,
                            sd = sd,
                            along = along,
                            con = con,
                            df = df)
  else
    new_bage_prior_rwzero(scale = scale,
                          along = along,
                          con = con,
                          df = df)
}


## HAS_TESTS
#' Random Walk Prior with Seasonal Effect
#'
#' Use a random walk with seasonal effects as a model for
#' a main effect, or use multiple random walks,
#' each with their own seasonal effects,
#' as a model for an interaction.
#' Typically used with terms that involve time.
#'
#' If `RW_Seas()` is used with an interaction,
#' a separate series is constructed
#' within each combination of the
#' 'by' variables.
#'
#' The 'along' dimension must have length at least
#' the larger of `n_seas` and 2.
#'
#' Argument `s` controls the size of innovations in the random walk.
#' Smaller values for `s` tend to produce smoother series.
#'
#' Argument `sd` controls variance in
#' initial values of the random walk. `sd` can be `0`.
#'
#' Argument `n_seas` controls the number of seasons. 
#' When using quarterly data, for instance,
#' `n_seas` should be `4`.
#'
#' Setting `s_seas` to `0` produces
#' seasonal effects that are the same
#' each year. Setting `s_seas` to a value
#' greater than `0` produces seasonal effects
#' that evolve over time.
#'
#' Supplying a value for `df` gives the random walk
#' t-distributed innovations. Seasonal effects
#' are not affected: their innovations stay normal.
#' See the section on t-distributed innovations below.
#'
#' @section Mathematical details:
#'
#' When `RW_Seas()` is used with a main effect,
#'
#' \deqn{\beta_j = \alpha_j + \lambda_j, \quad j = 1, \cdots, J}
#' \deqn{\alpha_1 \sim \text{N}(0, \mathtt{sd}^2)}
#' \deqn{\alpha_j \sim \text{N}(\alpha_{j-1}, \tau^2), \quad j = 2, \cdots, J}
#' \deqn{\lambda_j \sim \text{N}(0, \mathtt{sd\_seas}^2), \quad j = 1, \cdots, \mathtt{n\_seas} - 1}
#' \deqn{\lambda_j = -\sum_{s=1}^{\mathtt{n\_seas} - 1} \lambda_{j - s}, \quad j = \mathtt{n\_seas}, 2 \mathtt{n\_seas}, \cdots}
#' \deqn{\lambda_j \sim \text{N}(\lambda_{j-\mathtt{n\_seas}}, \omega^2), \quad \text{otherwise},}
#'
#' and when it is used with an interaction,
#'
#' \deqn{\beta_{u,v} = \alpha_{u,v} + \lambda_{u,v}, \quad v = 1, \cdots, V}
#' \deqn{\alpha_{u,1} \sim \text{N}(0, \mathtt{sd}^2)}
#' \deqn{\alpha_{u,v} \sim \text{N}(\alpha_{u,v-1}, \tau^2), \quad v = 2, \cdots, V}
#' \deqn{\lambda_{u,v} \sim \text{N}(0, \mathtt{sd\_seas}^2), \quad v = 1, \cdots, \mathtt{n\_seas} - 1}
#' \deqn{\lambda_{u,v} = -\sum_{s=1}^{\mathtt{n\_seas} - 1} \lambda_{u,v - s}, \quad v = \mathtt{n\_seas}, 2 \mathtt{n\_seas}, \cdots}
#' \deqn{\lambda_{u,v} \sim \text{N}(\lambda_{u,v-\mathtt{n\_seas}}, \omega^2), \quad \text{otherwise},}
#' 
#' where
#' - \eqn{\pmb{\beta}} is the main effect or interaction;
#' - \eqn{\alpha_j} or \eqn{\alpha_{u,v}} is an element of the random walk;
#' - \eqn{\lambda_j} or \eqn{\lambda_{u,v}} is an element of the seasonal effect;
#' - \eqn{j} denotes position within the main effect;
#' - \eqn{v} denotes position within the 'along' variable of the interaction; and
#' - \eqn{u} denotes position within the 'by' variable(s) of the interaction.
#'
#' Parameter \eqn{\omega} has a half-normal prior
#' \deqn{\omega \sim \text{N}^+(0, \mathtt{s\_seas}^2).}
#' If `s_seas` is set to 0, then \eqn{\omega} is 0,
#' and seasonal effects are time-invariant.
#'
#' Parameter \eqn{\tau} has a half-normal prior
#' \deqn{\tau \sim \text{N}^+(0, \mathtt{s}^2).}
#'
#' @inheritSection RW t-distributed innovations
#'
#' @inheritSection AR Constraints
#' 
#' @inheritParams AR
#' @inheritParams RW
#' @param n_seas Number of seasons
#' @param s_seas Scale for innovations
#' in seasonal effects. Can be `0`. When
#' greater than 0, seasonal effects vary
#' from year to year.
#' @param s Scale for prior for innovations in
#' random walk. Default is `1`. Must be positive.
#' @param sd Standard deviation
#' of initial value. Default is `1`.
#' Can be `0`.
#' @param sd_seas Standard deviation for
#' initial values of seasonal effects.
#' Default is `1`. Must be positive.
#'
#' @returns Object of class
#' `"bage_prior_rwrandomseasvary"`,
#' `"bage_prior_rwrandomseasfix"`,
#' `"bage_prior_rwzeroseasvary"`, or
#' `"bage_prior_rwzeroseasfix"`.
#'
#' @seealso
#' - [RW()] Random walk without seasonal effect
#' - [RW2_Seas()] Second-order random walk with seasonal effect
#' - [priors] Overview of priors implemented in \pkg{bage}
#' - [set_prior()] Specify prior for intercept,
#'   main effect, or interaction
#' - [Mathematical Details](https://bayesiandemography.github.io/bage/articles/vig02_math.html)
#'   vignette
#'
#' @examples
#' ## seasonal effects fixed
#' RW_Seas(n_seas = 4, s_seas = 0)
#'
#' ## seasonal effects evolve
#' RW_Seas(n_seas = 4, s_seas = 1)
#'
#' ## first term in random walk fixed at 0
#' RW_Seas(n_seas = 4, s_seas = 1, sd = 0)
#'
#' ## t-distributed innovations in random walk
#' RW_Seas(n_seas = 4, s_seas = 1, df = 4)
#' @export
RW_Seas <- function(n_seas,
                    s_seas,
                    s = 1,
                    sd = 1,
                    sd_seas = 1,
                    along = NULL,
                    con = c("none", "by"),
                    df = NULL) {
  check_n(n = n_seas, nm_n = "n_seas", min = 2L)
  check_scale(s, nm_x = "s", zero_ok = FALSE)
  check_scale(sd, nm_x = "sd", zero_ok = TRUE)
  check_scale(s_seas, nm_x = "s_seas", zero_ok = TRUE)
  check_scale(sd_seas, nm_x = "sd_seas", zero_ok = FALSE)
  check_df(df, nm_x = "df")
  n_seas <- as.integer(n_seas)
  scale <- as.double(s)
  sd <- as.double(sd)
  scale_seas <- as.double(s_seas)
  sd_seas <- as.double(sd_seas)
  if (!is.null(df))
    df <- as.double(df)
  if (!is.null(along))
    check_string(along, nm_x = "along")
  con <- match.arg(con)
  if (scale_seas > 0) {
    if (sd > 0)
      new_bage_prior_rwrandomseasvary(n_seas = n_seas,
                                      scale_seas = scale_seas,
                                      sd_seas = sd_seas,
                                      scale = scale,
                                      sd = sd,
                                      along = along,
                                      con = con,
                                      df = df)
    else
      new_bage_prior_rwzeroseasvary(n_seas = n_seas,
                                    scale_seas = scale_seas,
                                    sd_seas = sd_seas,
                                    scale = scale,
                                    along = along,
                                    con = con,
                                    df = df)
  }
  else {
    if (sd > 0)
      new_bage_prior_rwrandomseasfix(n_seas = n_seas,
                                     sd_seas = sd_seas,
                                     scale = scale,
                                     sd = sd,
                                     along = along,
                                     con = con,
                                     df = df)
    else
      new_bage_prior_rwzeroseasfix(n_seas = n_seas,
                                   sd_seas = sd_seas,
                                   scale = scale,
                                   along = along,
                                   con = con,
                                   df = df)
  }
}


## HAS_TESTS
#' Second-Order Random Walk Prior
#'
#' Use a second-order random walk as a model for
#' a main effect, or use multiple second-order random walks
#' as a model for an interaction.
#' A second-order random walk is
#' a random walk with drift where the
#' drift term varies. It is typically
#' used with terms that involve age or time,
#' where there are sustained
#' trends upward or downward.
#'
#' If `RW2()` is used with an interaction,
#' a separate random walk is constructed
#' within each combination of the
#' 'by' variables.
#'
#' Argument `s` controls the size of innovations.
#' Smaller values for `s` tend to give smoother series.
#'
#' Argument `sd` controls variance in
#' initial values. Setting `sd` to `0` fixes
#' initial values at `0`.
#'
#' Argument `sd_slope` controls variance in the
#' initial slope.
#'
#' @section Mathematical details:
#'
#' When `RW2()` is used with a main effect,
#'
#' \deqn{\beta_1 \sim \text{N}(0, \mathtt{sd}^2)}
#' \deqn{\beta_2 \sim \text{N}(\beta_1, \mathtt{sd\_slope}^2)} 
#' \deqn{\beta_j \sim \text{N}(2 \beta_{j-1} - \beta_{j-2}, \tau^2), \quad j = 3, \cdots, J}
#'
#' and when it is used with an interaction,
#'
#' \deqn{\beta_{u,1} \sim \text{N}(0, \mathtt{sd}^2)} 
#' \deqn{\beta_{u,2} \sim \text{N}(\beta_{u,1}, \mathtt{sd\_slope}^2)} 
#' \deqn{\beta_{u,v} \sim \text{N}(2\beta_{u,v-1} - \beta_{u,v-2}, \tau^2), \quad v = 3, \cdots, V}
#' 
#' where
#' - \eqn{\pmb{\beta}} is the main effect or interaction;
#' - \eqn{j} denotes position within the main effect;
#' - \eqn{v} denotes position within the 'along' variable of the interaction; and
#' - \eqn{u} denotes position within the 'by' variable(s) of the interaction.
#'
#' Parameter \eqn{\tau}
#' has a half-normal prior
#' \deqn{\tau \sim \text{N}^+(0, \mathtt{s}^2).}
#'
#' @inheritSection RW t-distributed innovations
#'
#' @inheritSection AR Constraints
#' 
#' @inheritParams AR
#' @inheritParams RW
#' @param s Scale for the prior for the innovations.
#' Default is `1`. Must be positive.
#' @param sd Standard deviation
#' of initial value. Default is `1`. Can be `0`.
#' @param sd_slope Standard deviation
#' of initial slope. Default is `1`.
#' Must be positive.
#'
#' @returns An object of class `"bage_prior_rw2random"`
#' or `"bage_prior_rw2zero"`.
#'
#' @seealso
#' - [RW()] Random walk
#' - [RW2_Seas()] Second order random walk with seasonal effect
#' - [AR()] Autoregressive with order k
#' - [AR1()] Autoregressive with order 1
#' - [Sp()] Smoothing via splines
#' - [SVD()] Smoothing over age via singular value decomposition
#' - [priors] Overview of priors implemented in \pkg{bage}
#' - [set_prior()] Specify prior for intercept,
#'   main effect, or interaction
#' - [Mathematical Details](https://bayesiandemography.github.io/bage/articles/vig02_math.html)
#'   vignette
#'
#' @examples
#' RW2()
#' RW2(s = 0.5)
#'
#' ## t-distributed innovations
#' RW2(df = 4)
#' @export
RW2 <- function(s = 1,
                sd = 1,
                sd_slope = 1,
                along = NULL,
                con = c("none", "by"),
                df = NULL) {
  check_scale(s, nm_x = "s", zero_ok = FALSE)
  check_scale(sd, nm_x = "sd", zero_ok = TRUE)
  check_scale(sd_slope, nm_x = "sd_slope", zero_ok = FALSE)
  check_df(df, nm_x = "df")
  if (!is.null(along))
    check_string(along, nm_x = "along")
  con <- match.arg(con)
  scale <- as.double(s)
  sd <- as.double(sd)
  sd_slope <- as.double(sd_slope)
  if (!is.null(df))
    df <- as.double(df)
  if (sd > 0)
    new_bage_prior_rw2random(scale = scale,
                             sd = sd,
                             sd_slope = sd_slope,
                             along = along,
                             con = con,
                             df = df)
  else
    new_bage_prior_rw2zero(scale = scale,
                           sd_slope = sd_slope,
                           along = along,
                           con = con,
                           df = df)
}


## HAS_TESTS
#' Second-Order Random Walk Prior with Autoregressive Errors
#'
#' Use one or more second-order random walks,
#' combined with an autoregressive
#' error term, to model a main effect
#' or an interaction. Typically used with time.
#'
#' If `RW2_AR()` is used with an interaction,
#' separate random walks are constructed along 
#' the 'along' variable, within each combination
#' of the 'by' variables.
#'
#' The 'along' dimension must have length at least
#' the larger of 3 and `n_coef + 1`.
#'
#' Parameters controlling the RW2 process:
#'
#' - `s_rw`
#' - `sd`
#' - `sd_slope`
#' - `df`
#'
#' Supplying a value for `df` gives the random walk
#' t-distributed innovations. The AR process is not
#' affected: its innovations stay normal. With `df`,
#' the scale of the random walk's innovations is
#' labelled `"scale_rw"` rather than `"sd_rw"`
#' in the output of [components()][components.bage_mod()].
#' See the section on t-distributed innovations below.
#'
#' Parameters controlling the AR process:
#'
#' - `n_coef`
#' - `s_ar`
#' - `shape1`
#' - `shape2`
#'
#' @section Mathematical details:
#'
#' When `RW2_AR()` is used with a main effect,
#'
#' \deqn{\beta_j = \alpha_j + \epsilon_j}
#' \deqn{\alpha_1 \sim \text{N}(0, \mathtt{sd}^2)}
#' \deqn{\alpha_2 \sim \text{N}(\alpha_1, \mathtt{sd\_slope}^2)}
#' \deqn{\alpha_j \sim \text{N}(2\alpha_{j-1} - \alpha_{j-2}, \tau^2), \quad j = 3, \cdots, J}
#' \deqn{\epsilon_j = \phi_1 \epsilon_{j-1} + \cdots + \phi_{\mathtt{n\_coef}} \epsilon_{j-\mathtt{n\_coef}} + \varepsilon_j}
#' \deqn{\varepsilon_j \sim \text{N}(0, \omega^2),}
#'
#' and when it is used with an interaction,
#'
#' \deqn{\beta_{u,v} = \alpha_{u,v} + \epsilon_{u,v}}
#' \deqn{\alpha_{u,1} \sim \text{N}(0, \mathtt{sd}^2)}
#' \deqn{\alpha_{u,2} \sim \text{N}(\alpha_{u,1}, \mathtt{sd\_slope}^2)}
#' \deqn{\alpha_{u,v} \sim \text{N}(2\alpha_{u,v-1} - \alpha_{u,v-2}, \tau^2), \quad v = 3, \cdots, V}
#' \deqn{\epsilon_{u,v} = \phi_1 \epsilon_{u,v-1} + \cdots + \phi_{\mathtt{n\_coef}} \epsilon_{u,v-\mathtt{n\_coef}} + \varepsilon_{u,v}}
#' \deqn{\varepsilon_{u,v} \sim \text{N}(0, \omega^2),}
#' 
#' where
#' - \eqn{\pmb{\beta}} is the main effect or interaction;
#' - \eqn{j} denotes position within the main effect;
#' - \eqn{u} denotes position within the 'by' variable(s) of the interaction; and
#' - \eqn{v} denotes position within the 'along' variable of the interaction.
#'
#' The \eqn{\tau} parameter in the random walk has prior 
#' \deqn{\tau \sim \text{N}^+(0, \mathtt{s\_rw}^2)}
#'
#' Internally, `RW2_AR()` derives a value for \eqn{\omega} that
#' gives \eqn{\epsilon_j} or \eqn{\epsilon_{u,v}} a marginal
#' variance of \eqn{\tilde{\tau}^2}. Parameter \eqn{\tilde{\tau}}
#' has a half-normal prior
#' \deqn{\tilde{\tau} \sim \text{N}^+(0, \mathtt{s\_ar}^2).}
#'
#' The AR coefficients \eqn{\phi_1, \cdots, \phi_{\mathtt{n\_coef}}}
#' are derived from partial autocorrelations
#' \eqn{r_1, \cdots, r_{\mathtt{n\_coef}}}.
#' Partial autocorrelation \eqn{r_k} is the correlation
#' between values \eqn{k} steps apart, after removing
#' the effect of the values in between.
#' Any set of partial autocorrelations between
#' \eqn{-1} and \eqn{1} gives a stationary AR process,
#' and every stationary AR process has exactly one such set.
#' Each partial autocorrelation has prior
#'
#' \deqn{\frac{r_k + 1}{2} \sim \text{Beta}(\mathtt{shape1}, \mathtt{shape2}).}
#'
#' Function [components()] reports the AR coefficients
#' \eqn{\phi_k}, not the partial autocorrelations.
#'
#' @inheritSection RW t-distributed innovations
#'
#' @inheritSection AR Constraints
#' 
#' @inheritParams AR
#' @inheritParams RW
#' @param s_rw Scale for the innovations in the
#' RW2 process. Default is `1`. Must be positive.
#' @param sd Standard deviation for initial term
#' in RW2 process. Default is `1`. Can be `0`.
#' @param sd_slope Standard deviation in the prior for
#' the initial slope of the RW2 process. Larger values imply
#' steeper slopes. Default is 1. Must be positive.
#' @param s_ar Scale for the prior for the marginal standard deviation
#' of the AR process. Default is `1`. Must be positive.
#'
#' @returns An object of class `"bage_prior_rw2randomar"`
#' or `"bage_prior_rw2zeroar"`.
#'
#' @seealso
#' - [RW2_AR1()] Special case of `RW2_AR()`
#' - [RW2()] Second-order random walk
#' - [AR()] AR process
#' - [priors] Overview of priors implemented in \pkg{bage}
#' - [set_prior()] Specify prior for intercept,
#'   main effect, or interaction
#' - [Mathematical Details](https://bayesiandemography.github.io/bage/articles/vig02_math.html)
#'   vignette
#'
#' @examples
#' RW2_AR()
#' RW2_AR(sd_slope = 2, n_coef = 3, s_ar = 0.5)
#'
#' ## t-distributed innovations in random walk
#' RW2_AR(df = 4)
#' @export
RW2_AR <- function(s_rw = 1,
                   sd = 1,
                   sd_slope = 1,
                   n_coef = 2,
                   s_ar = 1,
                   shape1 = 5,
                   shape2 = 5,
                   along = NULL,
                   con = c("none", "by"),
                   df = NULL) {
  check_scale(s_rw, nm_x = "s_rw", zero_ok = FALSE)
  check_scale(sd, nm_x = "sd", zero_ok = TRUE)
  check_scale(sd_slope, nm_x = "sd_slope", zero_ok = FALSE)
  check_n(n = n_coef, nm_n = "n_coef")
  check_scale(s_ar, nm_x = "s_ar", zero_ok = FALSE)
  check_scale(shape1, nm_x = "shape1", zero_ok = FALSE)
  check_scale(shape2, nm_x = "shape2", zero_ok = FALSE)
  check_df(df, nm_x = "df")
  if (!is.null(df))
    df <- as.double(df)
  if (!is.null(along))
    check_string(along, nm_x = "along")
  con <- match.arg(con)
  scale_rw <- as.double(s_rw)
  sd <- as.double(sd)
  sd_slope <- as.double(sd_slope)
  n_coef <- as.integer(n_coef)
  scale_ar <- as.double(s_ar)
  shape1 <- as.double(shape1)
  shape2 <- as.double(shape2)
  if (sd > 0)
    new_bage_prior_rw2randomar(scale_rw = scale_rw,
                               sd = sd,
                               sd_slope = sd_slope,
                               n_coef = n_coef,
                               shape1 = shape1,
                               shape2 = shape2,
                               min = -1,
                               max = 1,
                               scale_ar = scale_ar,
                               along = along,
                               con = con,
                               nm = "RW2_AR",
                               df = df)
  else
    new_bage_prior_rw2zeroar(scale_rw = scale_rw,
                             sd_slope = sd_slope,
                             n_coef = n_coef,
                             shape1 = shape1,
                             shape2 = shape2,
                             min = -1,
                             max = 1,
                             scale_ar = scale_ar,
                             along = along,
                             con = con,
                             nm = "RW2_AR",
                             df = df)
}


## HAS_TESTS
#' Second-Order Random Walk Prior with
#' First Order Autoregressive Errors
#'
#' Use one or more second-order random walks,
#' combined with an AR1
#' error term, to model a main effect
#' or an interaction. Typically used with time.
#'
#' If `RW2_AR1()` is used with an interaction,
#' separate random walks are constructed along 
#' the 'along' variable, within each combination
#' of the 'by' variables.
#'
#' The 'along' dimension must have length at least 3.
#'
#' Parameters controlling the RW2 process:
#'
#' - `s_rw`
#' - `sd`
#' - `sd_slope`
#' - `df`
#'
#' Supplying a value for `df` gives the random walk
#' t-distributed innovations. The AR process is not
#' affected: its innovations stay normal. With `df`,
#' the scale of the random walk's innovations is
#' labelled `"scale_rw"` rather than `"sd_rw"`
#' in the output of [components()][components.bage_mod()].
#' See the section on t-distributed innovations below.
#'
#' Parameters controlling the AR1 process:
#'
#' - `s_ar`
#' - `shape1`
#' - `shape2`
#' - `min`
#' - `max`
#'
#' @section Mathematical details:
#'
#' When `RW2_AR1()` is used with a main effect,
#'
#' \deqn{\beta_j = \alpha_j + \epsilon_j}
#' \deqn{\alpha_1 \sim \text{N}(0, \mathtt{sd}^2)}
#' \deqn{\alpha_2 \sim \text{N}(\alpha_1, \mathtt{sd\_slope}^2)}
#' \deqn{\alpha_j \sim \text{N}(2\alpha_{j-1} - \alpha_{j-2}, \tau^2), \quad j = 3, \cdots, J}
#' \deqn{\epsilon_j = \phi \epsilon_{j-1} + \varepsilon_j}
#' \deqn{\varepsilon_j \sim \text{N}(0, \omega^2),}
#'
#' and when it is used with an interaction,
#'
#' \deqn{\beta_{u,v} = \alpha_{u,v} + \epsilon_{u,v}}
#' \deqn{\alpha_{u,1} \sim \text{N}(0, \mathtt{sd}^2)}
#' \deqn{\alpha_{u,2} \sim \text{N}(\alpha_{u,1}, \mathtt{sd\_slope}^2)}
#' \deqn{\alpha_{u,v} \sim \text{N}(2\alpha_{u,v-1} - \alpha_{u,v-2}, \tau^2), \quad v = 3, \cdots, V}
#' \deqn{\epsilon_{u,v} = \phi \epsilon_{u,v-1} + \varepsilon_{u,v}}
#' \deqn{\varepsilon_{u,v} \sim \text{N}(0, \omega^2),}
#' 
#' where
#' - \eqn{\pmb{\beta}} is the main effect or interaction;
#' - \eqn{j} denotes position within the main effect;
#' - \eqn{u} denotes position within the 'by' variable(s) of the interaction; and
#' - \eqn{v} denotes position within the 'along' variable of the interaction.
#'
#' The \eqn{\tau} parameter in the random walk has prior 
#' \deqn{\tau \sim \text{N}^+(0, \mathtt{s\_rw}^2)}
#'
#' Internally, `RW2_AR1()` derives a value for \eqn{\omega} that
#' gives every element of \eqn{\epsilon} a marginal
#' variance of \eqn{\tilde{\tau}^2}. Parameter \eqn{\tilde{\tau}}
#' has a half-normal prior
#' \deqn{\tilde{\tau} \sim \text{N}^+(0, \mathtt{s\_ar}^2),}
#' where `s_ar` is provided by the user.
#'
#' Coefficient \eqn{\phi} is constrained
#' to lie strictly between `min` and `max`.
#' Its prior distribution is
#' 
#' \deqn{\phi = (\mathtt{max} - \mathtt{min}) \phi' + \mathtt{min}}
#' 
#' where
#' 
#' \deqn{\phi' \sim \text{Beta}(\mathtt{shape1}, \mathtt{shape2}).}
#'
#' @inheritSection RW t-distributed innovations
#'
#' @inheritSection AR Constraints
#' 
#' @inheritParams AR
#' @inheritParams RW
#' @param s_rw Scale for the innovations in the
#' RW2 process. Default is `1`. Must be positive.
#' @param sd Standard deviation for initial term
#' in RW2 process. Default is `1`. Can be `0`.
#' @param sd_slope Standard deviation in the prior for
#' the initial slope of RW2 process. Larger values imply
#' steeper slopes. Default is 1. Must be positive.
#' @param s_ar Scale for the prior for the marginal standard deviation
#' of the AR process. Default is `1`. Must be positive.
#' @param shape1,shape2 Parameters for beta-distribution prior
#' for the AR coefficient. Defaults are `5` and `5`.
#' Must be positive.
#' @param min,max Minimum and maximum values
#' for autocorrelation coefficient in AR1 process.
#' Defaults are `0.8` and `0.98`.
#' Must lie between `-1` and `1`.
#' The coefficient lies strictly between these values.
#'
#' @returns An object of class `"bage_prior_rw2randomar"`
#' or `"bage_prior_rw2zeroar"`.
#'
#' @seealso
#' - [RW2_AR()] Generalization of `RW2_AR1()`
#' - [Lin_AR1()] Linear with AR1 errors
#' - [RW2()] Second-order random walk
#' - [AR1()] AR1 process
#' - [priors] Overview of priors implemented in \pkg{bage}
#' - [set_prior()] Specify prior for intercept,
#'   main effect, or interaction
#' - [Mathematical Details](https://bayesiandemography.github.io/bage/articles/vig02_math.html)
#'   vignette
#'
#' @examples
#' RW2_AR1()
#' RW2_AR1(sd_slope = 2, s_ar = 0.5)
#'
#' ## t-distributed innovations in random walk
#' RW2_AR1(df = 4)
#' @export
RW2_AR1 <- function(s_rw = 1,
                    sd = 1,
                    sd_slope = 1,
                    s_ar = 1,
                    shape1 = 5,
                    shape2 = 5,
                    min = 0.8,
                    max = 0.98,
                    along = NULL,
                    con = c("none", "by"),
                    df = NULL) {
  check_scale(s_rw, nm_x = "s_rw", zero_ok = FALSE)
  check_scale(sd, nm_x = "sd", zero_ok = TRUE)
  check_scale(sd_slope, nm_x = "sd_slope", zero_ok = FALSE)
  check_scale(s_ar, nm_x = "s_ar", zero_ok = FALSE)
  check_scale(shape1, nm_x = "shape1", zero_ok = FALSE)
  check_scale(shape2, nm_x = "shape2", zero_ok = FALSE)
  check_df(df, nm_x = "df")
  check_min_max_ar(min = min, max = max)
  if (!is.null(df))
    df <- as.double(df)
  if (!is.null(along))
    check_string(along, nm_x = "along")
  con <- match.arg(con)
  scale_rw <- as.double(s_rw)
  sd <- as.double(sd)
  sd_slope <- as.double(sd_slope)
  scale_ar <- as.double(s_ar)
  shape1 <- as.double(shape1)
  shape2 <- as.double(shape2)
  min <- as.double(min)
  max <- as.double(max)
  if (sd > 0)
    new_bage_prior_rw2randomar(scale_rw = scale_rw,
                               sd = sd,
                               sd_slope = sd_slope,
                               n_coef = 1L,
                               shape1 = shape1,
                               shape2 = shape2,
                               min = min,
                               max = max,
                               scale_ar = scale_ar,
                               along = along,
                               con = con,
                               nm = "RW2_AR1",
                               df = df)
  else
    new_bage_prior_rw2zeroar(scale_rw = scale_rw,
                             sd_slope = sd_slope,
                             n_coef = 1L,
                             shape1 = shape1,
                             shape2 = shape2,
                             min = min,
                             max = max,
                             scale_ar = scale_ar,
                             along = along,
                             con = con,
                             nm = "RW2_AR1",
                             df = df)
}


## HAS_TESTS
#' Second-Order Random Walk Prior with 'Infant' Indicator
#'
#' Use a second-order random walk to model variation
#' over age, with an indicator variable for the first age group.
#' Designed for use in models of mortality rates.
#' 
#' A second-order random walk prior [RW2()]
#' works well for smoothing
#' mortality rates over age, except at age 0, where there
#' is a sudden jump in rates, reflecting the
#' special risks of infancy. The `RW2_Infant()`
#' extends the [RW2()] prior by adding an indicator
#' variable for the first age group.
#'
#' If `RW2_Infant()` is used in an interaction,
#' the 'along' dimension is always age, implying that
#' there is a separate random walk along age within each
#' combination of the 'by' variables.
#'
#' Argument `s` controls the size of innovations in the random walk.
#' Smaller values for `s` tend to give smoother series.
#'
#' Argument `sd_slope` controls the size of the
#' initial slope of the random walk.
#'
#' @section Mathematical details:
#'
#' When `RW2_Infant()` is used with a main effect,
#'
#' \deqn{\beta_1 \sim \text{N}(0, 1)}
#' \deqn{\beta_2 \sim \text{N}(0, \mathtt{sd\_slope}^2)}
#' \deqn{\beta_3 \sim \text{N}(2 \beta_2, \tau^2)}
#' \deqn{\beta_j \sim \text{N}(2 \beta_{j-1} - \beta_{j-2}, \tau^2), \quad j = 4, \cdots, J}
#'
#' and when it is used with an interaction,
#'
#' \deqn{\beta_{u,1} \sim \text{N}(0, 1)}
#' \deqn{\beta_{u,2} \sim \text{N}(0, \mathtt{sd\_slope}^2)}
#' \deqn{\beta_{u,3} \sim \text{N}(2 \beta_{u,2}, \tau^2)}
#' \deqn{\beta_{u,v} \sim \text{N}(2 \beta_{u,v-1} - \beta_{u,v-2}, \tau^2), \quad v = 4, \cdots, V}
#' 
#' where
#' - \eqn{\pmb{\beta}} is a main effect or interaction;
#' - \eqn{j} denotes position within the main effect;
#' - \eqn{v} denotes position within the 'along' variable of the interaction; and
#' - \eqn{u} denotes position within the 'by' variable(s) of the interaction.
#'
#' Parameter \eqn{\tau} has a half-normal prior
#' \deqn{\tau \sim \text{N}^+(0, \mathtt{s}^2).}
#'
#' @inheritSection RW t-distributed innovations
#'
#' @inheritSection AR Constraints
#' 
#' @inheritParams RW2
#' 
#' @param sd_slope Standard deviation
#' for initial slope of random walk. Default is `1`.
#' Must be positive.
#'
#' @returns Object of class `"bage_prior_rw2infant"`.
#'
#' @seealso
#' - [RW2()] Second-order random walk, without infant indicator
#' - [Sp()] Smoothing via splines
#' - [SVD()] Smoothing over age via singular value decomposition
#' - [priors] Overview of priors implemented in \pkg{bage}
#' - [set_prior()] Specify prior for intercept,
#'   main effect, or interaction
#' - [Mathematical Details](https://bayesiandemography.github.io/bage/articles/vig02_math.html)
#'   vignette
#'
#' @examples
#' RW2_Infant()
#' RW2_Infant(s = 0.1)
#'
#' ## t-distributed innovations
#' RW2_Infant(df = 4)
#' @export
RW2_Infant <- function(s = 1,
                       sd_slope = 1,
                       con = c("none", "by"),
                       df = NULL) {
  check_scale(s, nm_x = "s", zero_ok = FALSE)
  check_scale(sd_slope, nm_x = "sd_slope", zero_ok = FALSE)
  check_df(df, nm_x = "df")
  scale <- as.double(s)
  sd_slope <- as.double(sd_slope)
  if (!is.null(df))
    df <- as.double(df)
  con <- match.arg(con)
  new_bage_prior_rw2infant(scale = scale,
                           sd_slope = sd_slope,
                           con = con,
                           df = df)
}


## HAS_TESTS
#' Second-Order Random Walk Prior with Seasonal Effect
#'
#' Use a second-order random walk with
#' seasonal effects as a model for
#' a main effect, or use multiple second-order random walks,
#' each with their own seasonal effects,
#' as a model for an interaction.
#' Typically used with terms that involve time.
#'
#' If `RW2_Seas()` is used with an interaction,
#' a separate series is constructed within each
#' combination of the 'by' variables.
#'
#' The 'along' dimension must have length at least
#' the larger of `n_seas` and 3.
#'
#' Argument `s` controls the size of innovations in the random walk.
#' Smaller values for `s` tend to produce smoother series.
#'
#' Argument `n_seas` controls the number of seasons. 
#' When using quarterly data, for instance,
#' `n_seas` should be `4`.
#'
#' Setting `s_seas` to `0` produces
#' seasonal effects that are the same
#' each year. Setting `s_seas` to a value
#' greater than `0` produces seasonal effects
#' that evolve over time.
#'
#' Supplying a value for `df` gives the random walk
#' t-distributed innovations. Seasonal effects
#' are not affected: their innovations stay normal.
#' See the section on t-distributed innovations below.
#'
#' @section Mathematical details:
#'
#' When `RW2_Seas()` is used with a main effect,
#'
#' \deqn{\beta_j = \alpha_j + \lambda_j, \quad j = 1, \cdots, J}
#' \deqn{\alpha_1 \sim \text{N}(0, \mathtt{sd}^2)}
#' \deqn{\alpha_2 \sim \text{N}(\alpha_1, \mathtt{sd\_slope}^2)}
#' \deqn{\alpha_j \sim \text{N}(2 \alpha_{j-1} - \alpha_{j-2}, \tau^2), \quad j = 3, \cdots, J}
#' \deqn{\lambda_j \sim \text{N}(0, \mathtt{sd\_seas}^2), \quad j = 1, \cdots, \mathtt{n\_seas} - 1}
#' \deqn{\lambda_j = -\sum_{s=1}^{\mathtt{n\_seas} - 1} \lambda_{j - s}, \quad j = \mathtt{n\_seas}, 2 \mathtt{n\_seas}, \cdots}
#' \deqn{\lambda_j \sim \text{N}(\lambda_{j-\mathtt{n\_seas}}, \omega^2), \quad \text{otherwise},}
#'
#' and when it is used with an interaction,
#'
#' \deqn{\beta_{u,v} = \alpha_{u,v} + \lambda_{u,v}, \quad v = 1, \cdots, V}
#' \deqn{\alpha_{u,1} \sim \text{N}(0, \mathtt{sd}^2)}
#' \deqn{\alpha_{u,2} \sim \text{N}(\alpha_{u,1}, \mathtt{sd\_slope}^2)}
#' \deqn{\alpha_{u,v} \sim \text{N}(2 \alpha_{u,v-1} - \alpha_{u,v-2}, \tau^2), \quad v = 3, \cdots, V}
#' \deqn{\lambda_{u,v} \sim \text{N}(0, \mathtt{sd\_seas}^2), \quad v = 1, \cdots, \mathtt{n\_seas} - 1}
#' \deqn{\lambda_{u,v} = -\sum_{s=1}^{\mathtt{n\_seas} - 1} \lambda_{u,v - s}, \quad v = \mathtt{n\_seas}, 2 \mathtt{n\_seas}, \cdots}
#' \deqn{\lambda_{u,v} \sim \text{N}(\lambda_{u,v-\mathtt{n\_seas}}, \omega^2), \quad \text{otherwise},}
#' 
#' where
#' - \eqn{\pmb{\beta}} is the main effect or interaction;
#' - \eqn{\alpha_j} or \eqn{\alpha_{u,v}} is an element of the random walk;
#' - \eqn{\lambda_j} or \eqn{\lambda_{u,v}} is an element of the seasonal effect;
#' - \eqn{j} denotes position within the main effect;
#' - \eqn{v} denotes position within the 'along' variable of the interaction; and
#' - \eqn{u} denotes position within the 'by' variable(s) of the interaction.
#'
#' Parameter \eqn{\omega} has a half-normal prior
#' \deqn{\omega \sim \text{N}^+(0, \mathtt{s\_seas}^2).}
#' If `s_seas` is set to 0, then \eqn{\omega} is 0,
#' and the seasonal effects are fixed over time.
#'
#' Parameter \eqn{\tau} has a half-normal prior
#' \deqn{\tau \sim \text{N}^+(0, \mathtt{s}^2).}
#' 
#' @inheritSection RW t-distributed innovations
#'
#' @inheritSection AR Constraints
#'
#' @inheritParams RW_Seas
#' 
#' @param sd_slope Standard deviation
#' for initial slope of random walk. Default is `1`.
#' Must be positive.
#'
#' @returns Object of class
#' `"bage_prior_rw2randomseasvary"`,
#' `"bage_prior_rw2randomseasfix"`,
#' `"bage_prior_rw2zeroseasvary"`, or
#' `"bage_prior_rw2zeroseasfix"`.
#'
#' @seealso
#' - [RW2()] Second-order random walk without seasonal effect
#' - [RW_Seas()] Random walk with seasonal effect
#' - [priors] Overview of priors implemented in \pkg{bage}
#' - [set_prior()] Specify prior for intercept,
#'   main effect, or interaction
#' - [Mathematical Details](https://bayesiandemography.github.io/bage/articles/vig02_math.html)
#'   vignette
#'
#' @examples
#' ## seasonal effects fixed
#' RW2_Seas(n_seas = 4, s_seas = 0)
#'
#' ## seasonal effects evolve
#' RW2_Seas(n_seas = 4, s_seas = 1)
#'
#' ## first term in random walk fixed at 0
#' RW2_Seas(n_seas = 4, s_seas = 1, sd = 0)
#'
#' ## t-distributed innovations in random walk
#' RW2_Seas(n_seas = 4, s_seas = 1, df = 4)
#' @export
RW2_Seas <- function(n_seas,
                     s_seas,
                     s = 1,
                     sd = 1,
                     sd_slope = 1,
                     sd_seas = 1,
                     along = NULL,
                     con = c("none", "by"),
                     df = NULL) {
  check_n(n = n_seas, nm_n = "n_seas", min = 2L)
  check_scale(s, nm_x = "s", zero_ok = FALSE)
  check_scale(sd, nm_x = "sd", zero_ok = TRUE)
  check_scale(sd_slope, nm_x = "sd_slope", zero_ok = FALSE)
  check_scale(s_seas, nm_x = "s_seas", zero_ok = TRUE)
  check_scale(sd_seas, nm_x = "sd_seas", zero_ok = FALSE)
  check_df(df, nm_x = "df")
  n_seas <- as.integer(n_seas)
  scale <- as.double(s)
  sd <- as.double(sd)
  sd_slope <- as.double(sd_slope)
  scale_seas = as.double(s_seas)
  sd_seas = as.double(sd_seas)
  if (!is.null(df))
    df <- as.double(df)
  if (!is.null(along))
    check_string(along, nm_x = "along")
  con <- match.arg(con)
  if (scale_seas > 0) {
    if (sd > 0) 
      new_bage_prior_rw2randomseasvary(n_seas = n_seas,
                                       scale_seas = scale_seas,
                                       sd_seas = sd_seas,
                                       scale = scale,
                                       sd = sd,
                                       sd_slope = sd_slope,
                                       along = along,
                                       con = con,
                                       df = df)
    else
      new_bage_prior_rw2zeroseasvary(n_seas = n_seas,
                                     scale_seas = scale_seas,
                                     sd_seas = sd_seas,
                                     scale = scale,
                                     sd_slope = sd_slope,
                                     along = along,
                                     con = con,
                                     df = df)
  }
  else {
    if (sd > 0) 
      new_bage_prior_rw2randomseasfix(n_seas = n_seas,
                                      sd_seas = sd_seas,
                                      scale = scale,
                                      sd = sd,
                                      sd_slope = sd_slope,
                                      along = along,
                                      con = con,
                                      df = df)
    else
      new_bage_prior_rw2zeroseasfix(n_seas = n_seas,
                                    sd_seas = sd_seas,
                                    scale = scale,
                                    sd_slope = sd_slope,
                                    along = along,
                                    con = con,
                                    df = df)
  }    
}


## HAS_TESTS
#' P-Spline Prior
#'
#' Use a p-spline (penalised spline) to model main
#' effects or interactions. Typically used with age,
#' but can be used with any variable where outcomes are
#' expected to vary smoothly from one element to the next.
#'
#' If `Sp()` is used with an interaction,
#' separate splines are used for the 'along' variable within
#' each combination of the
#' 'by' variables.
#'
#' The 'along' dimension must have length at least 4.
#'
#' @section Mathematical details:
#'
#' When `Sp()` is used with a main effect,
#'
#' \deqn{\pmb{\beta} = \pmb{X} \pmb{\alpha}}
#'
#' where
#' - \eqn{\pmb{\beta}} is the main effect;
#' - \eqn{J} is the number of elements of \eqn{\pmb{\beta}};
#' - \eqn{\pmb{X}} is a \eqn{J \times n} matrix of
#'   spline basis functions; and
#' - \eqn{n} is `n_comp`.
#'
#' When `Sp()` is used with an interaction,
#'
#' \deqn{\pmb{\beta}_u = \pmb{X} \pmb{\alpha}_u, \quad u = 1, \cdots, U}
#'
#' where
#' - \eqn{\pmb{\beta}_u} is a subvector of \eqn{\pmb{\beta}} holding
#'   values for the \eqn{u}th combination of the 'by' variables;
#' - \eqn{V} is the number of elements of \eqn{\pmb{\beta}_u};
#' - \eqn{U} is the number of combinations of the 'by' variables;
#' - \eqn{\pmb{X}} is a \eqn{V \times n} matrix of
#'   spline basis functions; and
#' - \eqn{n} is `n_comp`.
#'
#' The elements of \eqn{\pmb{\alpha}} or \eqn{\pmb{\alpha}_u} are assumed
#' to follow a [second-order random walk][RW2()].
#'
#' @inheritSection AR Constraints
#' 
#' @inheritParams AR
#' @param s Scale for the prior for the innovations.
#' Default is `1`. Must be positive.
#' @param sd Standard deviation in prior for first
#' element of random walk. Must be positive.
#' @param sd_slope Standard deviation in prior
#' for initial slope of random walk. Default is `1`.
#' Must be positive.
#' @param n_comp Number of spline basis functions (components)
#' to use. Must be at least 4.
#'
#' @returns An object of class `"bage_prior_spline"`.
#'
#' @seealso
#' - [RW()] Smoothing via random walk
#' - [RW2()] Smoothing via second-order random walk
#' - [SVD()] Smoothing of age via singular value decomposition
#' - [priors] Overview of priors implemented in \pkg{bage}
#' - [set_prior()] Specify prior for intercept,
#'   main effect, or interaction
#' - [splines::bs()] Function used by \pkg{bage} to construct
#'   spline basis functions
#' - [Mathematical Details](https://bayesiandemography.github.io/bage/articles/vig02_math.html)
#'   vignette
#'
#' @references
#' - Eilers, P.H.C. and Marx B. (1996).
#'   "Flexible smoothing with B-splines and penalties".
#'   Statistical Science. 11 (2): 89–121.
#'
#' @examples
#' Sp()
#' Sp(n_comp = 10)
#' @export
Sp <- function(n_comp = NULL,
               s = 1,
               sd = 1,
               sd_slope = 1,
               along = NULL,
               con = c("none", "by")) {
  if (!is.null(n_comp)) {
    check_n(n = n_comp, nm_n = "n_comp", min = 4L)
    n_comp <- as.integer(n_comp)
  }
  check_scale(s, nm_x = "s", zero_ok = FALSE)
  check_scale(sd, nm_x = "sd", zero_ok = FALSE)
  check_scale(sd_slope, nm_x = "sd_slope", zero_ok = FALSE)
  scale <- as.double(s)
  sd <- as.double(sd)
  sd_slope <- as.double(sd_slope)
  if (!is.null(along))
    check_string(x = along, nm_x = "along")
  con <- match.arg(con)
  new_bage_prior_spline(n_comp = n_comp,
                        scale = scale,
                        sd = sd, 
                        sd_slope = sd_slope,
                        along = along,
                        con = con)
}


## HAS_TESTS
#' SVD-Based Prior for Age or Age-Sex Profiles
#'
#' Use components from a Singular Value Decomposition (SVD)
#' to model a main effect or interaction involving age.
#'
#' A `SVD()` prior assumes that the age, age-sex, or age-gender
#' profiles for the quantity
#' being modelled looks like they were drawn at random
#' from an external demographic database. For instance,
#' the prior obtained via
#' ```
#' SVD(HMD)
#' ```
#' assumes that age or age-sex profiles look like
#' they were drawn from the
#' [Human Mortality Database](https://www.mortality.org).
#'
#' If `SVD()` is used with an interaction involving
#' variables other than age and sex/gender,
#' separate profiles are constructed
#' within each combination of other variables.
#'
#' \pkg{bage} chooses the appropriate age-specific
#' or age-sex-specific SVD values internally.
#' The choice depends on the model term that the
#' `SVD()` prior is applied to, and on the
#' age labels used in `data` argument to
#' [mod_pois()], [mod_binom()] or [mod_norm()].
#' \pkg{bage} makes its choice when [set_prior()]
#' is called.
#'
#' @section Joint or independent SVDs:
#'
#' Two possible ways of extracting patterns
#' from age-sex-specific data are
#'
#' 1. carry out separate SVDs on separate datasets for
#'    each sex/gender; or
#' 1. carry out a single SVD on dataset that has separate
#'    entries for each sex/gender.
#'
#' Option 1 is more flexible. Option 2 is
#' more robust to sampling or measurement errors.
#' Option 1 is obtained by setting the `indep`
#' argument to `TRUE`. Option 2
#' is obtained by setting the `indep` argument to `FALSE`.
#' The default is `TRUE`.
#' 
#' @section Mathematical details:
#'
#' In the formulas below, \eqn{n} is the number of SVD
#' components used by the prior. \eqn{\pmb{F}} or
#' \eqn{\pmb{F}_s} is formed from the first \eqn{n}
#' components. \eqn{\pmb{g}} or \eqn{\pmb{g}_s} is the
#' offset calculated from those same \eqn{n} components.
#' The scaled SVD stores a separate offset for every
#' component count, and the prior uses the one for
#' \eqn{n}.
#'
#' **Case 1: Term involving age and no other variables**
#' 
#' When `SVD()` is used with an age main effect,
#' 
#' \deqn{\pmb{\beta} = \pmb{F} \pmb{\alpha} + \pmb{g},}
#'
#' where
#' - \eqn{\pmb{\beta}} is an age main effect;
#' - \eqn{J} is the number of elements of \eqn{\pmb{\beta}};
#' - \eqn{n} is the number of components from the SVD;
#' - \eqn{\pmb{F}} is a known matrix with dimension \eqn{J \times n}; and
#' - \eqn{\pmb{g}} is a known vector with \eqn{J} elements.
#' 
#' \eqn{\pmb{F}} and \eqn{\pmb{g}} are constructed from
#' a large database of age-specific demographic estimates
#' by performing an SVD and standardizing. Standardizing
#' uses the means and sample standard deviations of the
#' \eqn{n} components in use, and \eqn{\pmb{g}} is the
#' resulting offset for those components.
#'
#' \eqn{\pmb{\alpha}} has prior
#' \deqn{\pmb{\alpha} \sim \text{N}(\pmb{0}, I_n),}
#' where \eqn{I_n} is an \eqn{n \times n} identity matrix.
#'
#' **Case 2: Term involving age and non-sex, non-gender variable(s)**
#'
#' When `SVD()` is used with an interaction that involves age but that
#' does not involve sex or gender,
#'
#' \deqn{\pmb{\beta}_u = \pmb{F} \pmb{\alpha}_u + \pmb{g},}
#'
#' where
#' - \eqn{\pmb{\beta}_u} is a subvector of \eqn{\pmb{\beta}} holding
#'   values for the \eqn{u}th combination of the non-age variables;
#' - \eqn{V} is the number of elements of \eqn{\pmb{\beta}_u};
#' - \eqn{n} is the number of components from the SVD;
#' - \eqn{\pmb{F}} is a known matrix with dimension \eqn{V \times n}; and
#' - \eqn{\pmb{g}} is a known vector with \eqn{V} elements.
#'
#' \eqn{\pmb{\alpha}_u} has prior
#' \deqn{\pmb{\alpha}_u \sim \text{N}(\pmb{0}, I_n),}
#' where \eqn{I_n} is an \eqn{n \times n} identity matrix.
#' 
#' **Case 3: Term involving age, sex/gender, and no other variables**
#'
#' When `SVD()` is used with an interaction that involves
#' age and sex or gender, there are two sub-cases, depending on
#' the value of `indep`.
#'
#' When `indep` is `TRUE`,
#' 
#' \deqn{\pmb{\beta}_{s} = \pmb{F}_s \pmb{\alpha}_{s} + \pmb{g}_s,}
#'
#' and when `indep` is `FALSE`,
#'
#' \deqn{\pmb{\beta} = \pmb{F} \pmb{\alpha} + \pmb{g},}
#'
#' where
#' - \eqn{\pmb{\beta}} is an interaction involving age and sex/gender;
#' - \eqn{\pmb{\beta}_{s}} is a subvector of \eqn{\pmb{\beta}},
#'   holding values for sex/gender \eqn{s};
#' - \eqn{J} is the number of elements in \eqn{\pmb{\beta}};
#' - \eqn{S} is the number of sexes/genders;
#' - \eqn{n} is the number of components from the SVD;
#' - \eqn{\pmb{F}_s} is a known \eqn{(J/S) \times n} matrix, specific
#'   to sex/gender \eqn{s};
#' - \eqn{\pmb{g}_s} is a known vector with \eqn{J/S} elements,
#'   specific to sex/gender \eqn{s};
#' - \eqn{\pmb{F}} is a known \eqn{J \times n} matrix, with values
#'   for all sexes/genders; and
#' - \eqn{\pmb{g}} is a known vector with \eqn{J} elements, with values
#'   for all sexes/genders.
#'
#' \eqn{\pmb{\alpha}_s} and \eqn{\pmb{\alpha}} have prior
#' \deqn{\pmb{\alpha}_s \sim \text{N}(\pmb{0}, I_n)}
#' \deqn{\pmb{\alpha} \sim \text{N}(\pmb{0}, I_n),}
#' where \eqn{I_n} is an \eqn{n \times n} identity matrix.
#'

#' **Case 4: Term involving age, sex/gender, and other variable(s)**
#'
#' When `SVD()` is used with an interaction that involves
#' age, sex or gender, and other variables, there are two sub-cases,
#' depending on the value of `indep`.
#'
#' When `indep` is `TRUE`,
#' 
#' \deqn{\pmb{\beta}_{u,s} = \pmb{F}_s \pmb{\alpha}_{u,s} + \pmb{g}_s,}
#'
#' and when `indep` is `FALSE`,
#'
#' \deqn{\pmb{\beta}_u = \pmb{F} \pmb{\alpha}_u + \pmb{g},}
#'
#' where
#' - \eqn{\pmb{\beta}} is an interaction involving age, sex/gender,
#'   and other variables;
#' - \eqn{\pmb{\beta}_{u,s}} is a subvector of \eqn{\pmb{\beta}},
#'   holding values for sex/gender \eqn{s} for the \eqn{u}th
#'   combination of the other variables;
#' - \eqn{V} is the number of elements in \eqn{\pmb{\beta}_u};
#' - \eqn{S} is the number of sexes/genders;
#' - \eqn{n} is the number of components from the SVD;
#' - \eqn{\pmb{F}_s} is a known \eqn{(V/S) \times n} matrix, specific
#'   to sex/gender \eqn{s};
#' - \eqn{\pmb{g}_s} is a known vector with \eqn{V/S} elements,
#'   specific to sex/gender \eqn{s};
#' - \eqn{\pmb{F}} is a known \eqn{V \times n} matrix, with values
#'   for all sexes/genders; and
#' - \eqn{\pmb{g}} is a known vector with \eqn{V} elements, with values
#'   for all sexes/genders.
#'
#' \eqn{\pmb{\alpha}_{u,s}} and \eqn{\pmb{\alpha}_u} have prior
#' \deqn{\pmb{\alpha}_{u,s} \sim \text{N}(\pmb{0}, I_n)}
#' \deqn{\pmb{\alpha}_u \sim \text{N}(\pmb{0}, I_n),}
#' where \eqn{I_n} is an \eqn{n \times n} identity matrix.
#' 
#' @section Scaled SVDs of demographic databases in bage:
#'
#' - \code{\link{HMD}} Mortality rates from the
#' [Human Mortality Database](https://www.mortality.org).
#' - \code{\link{HFD}} Fertility rates from the
#' [Human Fertility Database](https://www.humanfertility.org).
#' - \code{\link{LFP}} Labor force participation
#' rates from the [OECD](https://data-explorer.oecd.org).
#'
#' @param ssvd Object of class `"bage_ssvd"`
#' holding a scaled SVD. See below for scaled SVDs
#' of databases currently available in \pkg{bage}.
#' @param v Version of scaled SVD components
#' to use. If no value is supplied, the most
#' recent version is used.
#' @param n_comp Number of components from scaled SVD
#' to use in modelling. The default is `3`.
#' @param indep Whether to use separate or
#' combined SVDs in terms involving sex or gender.
#' Default is `TRUE`.
#' See below for details.
#'
#' @returns An object of class `"bage_prior_svd"`.
#'
#' @seealso
#' - [SVD_AR()], [SVD_AR1()], [SVD_RW()], [SVD_RW2()] SVD priors for
#'   time-varying age profiles;
#' - [RW()] Smoothing via random walk
#' - [RW2()] Smoothing via second-order random walk
#' - [Sp()] Smoothing via splines
#' - [Scaled SVDs][svds] Overview of scaled SVDs
#'   implemented in \pkg{bage}
#' - [priors] Overview of priors implemented in \pkg{bage}
#' - [set_prior()] Specify prior for intercept,
#'   main effect, or interaction
#' - [set_var_sexgender()] Identify sex or gender variable in data
#'
#' @references
#' - For details of the construction of
#'   scaled SVDs see the
#'   [Mathematical Details](https://bayesiandemography.github.io/bage/articles/vig02_math.html)
#'   vignette
#'
#' @examples
#' SVD(HMD) 
#' SVD(HMD, n_comp = 2)
#' @export
SVD <- function(ssvd,
                v = NULL,
                n_comp = 3,
                indep = TRUE) {
  nm_ssvd <- deparse1(substitute(ssvd))
  check_is_ssvd(x = ssvd, nm_x = "ssvd")
  check_v_ssvd(v = v, ssvd = ssvd, nm_ssvd = nm_ssvd)
  check_n_comp_svd(n_comp = n_comp, ssvd = ssvd)
  n_comp <- as.integer(n_comp)
  check_flag(x = indep, nm_x = "indep")
  new_bage_prior_svd(ssvd = ssvd,
                     nm_ssvd = nm_ssvd,
                     v = v,
                     n_comp = n_comp,
                     indep = indep)
}


## HAS_TESTS
#' Dynamic SVD-Based Priors for Age Profiles or Age-Sex Profiles
#'
#' Use components from a Singular Value Decomposition (SVD)
#' to model an interaction involving age and time, or age,
#' sex/gender and time, where the coefficients evolve over time.
#'
#' `SVD_AR()`, `SVD_AR1()`,
#' `SVD_Lin()`,
#' `SVD_RW()`, `SVD_RW2()`,
#'  `SVD_DRW()`, and `SVD_DRW2()`
#' priors assume that, in any given period,
#' the age profiles or age-sex profiles for the quantity
#' being modelled looks like they were drawn at random
#' from an external demographic database. For instance,
#' the `SVD_AR()` prior obtained via
#' ```
#' SVD_AR(HMD)
#' ```
#' assumes that profiles look like
#' they were obtained from the
#' [Human Mortality Database](https://www.mortality.org).
#'
#'
#' @section Mathematical details:
#'
#' An age-profile or age-sex profile in period \eqn{t}
#' is a linear function of the SVD
#' coefficients. The precise relationship
#' depends on whether the term contains a
#' sex or gender variable, whether it contains any further variables,
#' and on `indep`:
#'
#' |  | `indep = TRUE` | `indep = FALSE` |
#' | --- | --- | --- |
#' | No sex or gender, no other variables | \eqn{\pmb{\beta}_t = \pmb{F}\pmb{\alpha}_t + \pmb{g}} | \eqn{\pmb{\beta}_t = \pmb{F}\pmb{\alpha}_t + \pmb{g}} |
#' | No sex or gender, and other variables | \eqn{\pmb{\beta}_{u,t} = \pmb{F}\pmb{\alpha}_{u,t} + \pmb{g}} | \eqn{\pmb{\beta}_{u,t} = \pmb{F}\pmb{\alpha}_{u,t} + \pmb{g}} |
#' | Sex or gender, no other variables | \eqn{\pmb{\beta}_{s,t} = \pmb{F}_s\pmb{\alpha}_{s,t} + \pmb{g}_s} | \eqn{\pmb{\beta}_t = \pmb{F}\pmb{\alpha}_t + \pmb{g}} |
#' | Sex or gender, and other variables | \eqn{\pmb{\beta}_{u,s,t} = \pmb{F}_s\pmb{\alpha}_{u,s,t} + \pmb{g}_s} | \eqn{\pmb{\beta}_{u,t} = \pmb{F}\pmb{\alpha}_{u,t} + \pmb{g}} |
#'
#' where
#' - \eqn{\pmb{\beta}_t} is an age profile or age-sex/gender
#'   profile in period \eqn{t};
#' - \eqn{\pmb{\beta}_{s,t}} is the age profile for sex/gender
#'   \eqn{s} in period \eqn{t};
#' - \eqn{\pmb{\beta}_{u,t}} is a profile in period \eqn{t} for the
#'   \eqn{u}th combination of variables other than age, sex/gender,
#'   and time;
#' - \eqn{\pmb{\beta}_{u,s,t}} is a profile for sex/gender \eqn{s},
#'   and the \eqn{u}th combination of variables other than age, sex/gender,
#'   and time.
#'
#' \eqn{\pmb{F}}, \eqn{\pmb{F}_s}, \eqn{\pmb{g}},
#' and \eqn{\pmb{g}_s} are constructed from
#' a large database of age-specific demographic estimates
#' by performing an SVD and standardizing.
#' \eqn{\pmb{g}} and \eqn{\pmb{g}_s} are the offsets calculated
#' from the \eqn{n} components in use. The scaled SVD stores
#' an offset for every component count, and the prior uses
#' the one for \eqn{n}.
#' They have the following form:
#'
#' |  | `indep = TRUE` | `indep = FALSE` |
#' | --- | --- | --- |
#' | No sex or gender, no other variables | \eqn{\pmb{F}} is \eqn{J \times n}; \eqn{\pmb{g}} has \eqn{J} elements | \eqn{\pmb{F}} is \eqn{J \times n}; \eqn{\pmb{g}} has \eqn{J} elements |
#' | No sex or gender, and other variables | \eqn{\pmb{F}} is \eqn{V \times n}; \eqn{\pmb{g}} has \eqn{V} elements | \eqn{\pmb{F}} is \eqn{V \times n}; \eqn{\pmb{g}} has \eqn{V} elements |
#' | Sex or gender, no other variables | \eqn{\pmb{F}_s} is \eqn{(J/S) \times n}; \eqn{\pmb{g}_s} has \eqn{J/S} elements | \eqn{\pmb{F}} is \eqn{J \times n}; \eqn{\pmb{g}} has \eqn{J} elements |
#' | Sex or gender, and other variables | \eqn{\pmb{F}_s} is \eqn{(V/S) \times n}; \eqn{\pmb{g}_s} has \eqn{V/S} elements | \eqn{\pmb{F}} is \eqn{V \times n}; \eqn{\pmb{g}} has \eqn{V} elements |
#'
#' - \eqn{J} is the number of elements of \eqn{\pmb{\beta}_t};
#' - \eqn{V} is the number of elements of \eqn{\pmb{\beta}_{u,t}};
#' - \eqn{S} is the number of sexes/genders; and
#' - \eqn{n} is the number of components from the SVD.
#'
#' Each coefficient vector obeys the recursion below. (Initial
#' values are omitted.) When `indep` is `TRUE`, the same recursion
#' applies to \eqn{\pmb{\alpha}_{s,t}} in place of \eqn{\pmb{\alpha}_t},
#' and to \eqn{\pmb{\alpha}_{u,s,t}} in place of \eqn{\pmb{\alpha}_{u,t}}.
#'
#' | Prior | No other variables | Other variables |
#' | --- | --- | --- |
#' | `SVD_RW()` | \eqn{\pmb{\alpha}_t = \pmb{\alpha}_{t-1} + \pmb{\epsilon}_t} | \eqn{\pmb{\alpha}_{u,t} = \pmb{\alpha}_{u,t-1} + \pmb{\epsilon}_{u,t}} |
#' | `SVD_RW2()` | \eqn{\pmb{\alpha}_t = 2\pmb{\alpha}_{t-1} - \pmb{\alpha}_{t-2} + \pmb{\epsilon}_t} | \eqn{\pmb{\alpha}_{u,t} = 2\pmb{\alpha}_{u,t-1} - \pmb{\alpha}_{u,t-2} + \pmb{\epsilon}_{u,t}} |
#' | `SVD_AR()` | \eqn{\pmb{\alpha}_t = \phi_1\pmb{\alpha}_{t-1} + \cdots + \phi_n\pmb{\alpha}_{t-n} + \pmb{\epsilon}_t} | \eqn{\pmb{\alpha}_{u,t} = \phi_1\pmb{\alpha}_{u,t-1} + \cdots + \phi_n\pmb{\alpha}_{u,t-n} + \pmb{\epsilon}_{u,t}} |
#' | `SVD_AR1()` | \eqn{\pmb{\alpha}_t = \phi\pmb{\alpha}_{t-1} + \pmb{\epsilon}_t} | \eqn{\pmb{\alpha}_{u,t} = \phi\pmb{\alpha}_{u,t-1} + \pmb{\epsilon}_{u,t}} |
#' | `SVD_DRW()` | \eqn{\pmb{\alpha}_t = \phi\pmb{\alpha}_{t-1} + \pmb{\epsilon}_t} | \eqn{\pmb{\alpha}_{u,t} = \phi\pmb{\alpha}_{u,t-1} + \pmb{\epsilon}_{u,t}} |
#' | `SVD_DRW2()` | \eqn{\pmb{\alpha}_t = \pmb{\alpha}_{t-1} + \phi(\pmb{\alpha}_{t-1} - \pmb{\alpha}_{t-2}) + \pmb{\epsilon}_t} | \eqn{\pmb{\alpha}_{u,t} = \pmb{\alpha}_{u,t-1} + \phi(\pmb{\alpha}_{u,t-1} - \pmb{\alpha}_{u,t-2}) + \pmb{\epsilon}_{u,t}} |
#' | `SVD_Lin()` | \eqn{\pmb{\alpha}_t = (t - (T+1)/2)\pmb{\eta} + \pmb{\epsilon}_t} | \eqn{\pmb{\alpha}_{u,t} = (t - (T+1)/2)\pmb{\eta} + \pmb{\epsilon}_{u,t}} |
#'
#' \eqn{\pmb{\eta}} is the \eqn{n}-vector of slopes, with one element
#' per component. The time dimension in `SVD_RW()` must have length
#' at least 2.
#'
#' For details on the time series models, including the initial values,
#' see [AR()], [AR1()], [Lin()], [RW()], [RW2()], [DRW()], and [DRW2()].
#' 
#' @inheritSection AR Constraints
#'
#' @inheritSection SVD Scaled SVDs of demographic databases in bage
#'
#' @inheritSection RW t-distributed innovations
#'
#' @inheritParams SVD
#' @param n_coef Number of AR coefficients in `SVD_AR()`.
#' @param s Scale for the standard deviation in the time series model.
#' Smaller values concentrate the coefficients more tightly around
#' the mean of that model. See the help for the corresponding
#' time series prior. Default is `1`. Must be positive, except in
#' `SVD_Lin()`, where it can be `0`.
#' @param sd Standard deviation
#' of initial value for random walks. Default is `1`.
#' Can be `0`.
#' @param mean_slope Mean in prior for initial
#' slope. Default is `0`.
#' @param sd_slope Standard deviation in prior
#' for initial slope. Default is `1`. Must be positive.
#' @param shape1,shape2 Parameters for prior
#' for partial autocorrelations in `SVD_AR()`, and for
#' coefficients in `SVD_AR1()`, `SVD_DRW()`, and `SVD_DRW2()`.
#' Defaults are `5` and `5`. Must be positive.
#' @param min,max Minimum and maximum values
#' for autocorrelation coefficient in `SVD_AR1()`,
#' `SVD_DRW()`, and `SVD_DRW2()`.
#' Defaults are `0.8` and `0.98`.
#' Must lie between `-1` and `1`.
#' The coefficient lies strictly between these values.
#' @param con Constraints on parameters.
#' Current choices are `"none"` and `"by"`.
#' Default is `"none"`. See below for details.
#' @param df Degrees of freedom for innovations
#' in `SVD_RW()`, `SVD_RW2()`, `SVD_DRW()`, and `SVD_DRW2()`.
#' If `NULL` (the default), innovations are
#' normally distributed. If a positive number,
#' possibly `Inf`, innovations have a t distribution
#' with `df` degrees of freedom. See below for details.
#'
#' @returns An object inheriting from class
#' `"bage_prior"`.
#'
#' @seealso
#' - [SVD()] SVD prior for non-time-varying terms
#' - [Lin()] Linear with independent errors
#' - [RW()] Smoothing via random walk
#' - [RW2()] Smoothing via second-order random walk
#' - [DRW()] Smoothing via damped random walk
#' - [DRW2()] Smoothing via damped second-order random walk
#' - [Sp()] Smoothing via splines
#' - [Scaled SVDs][svds] Overview of scaled SVDs
#'   implemented in \pkg{bage}
#' - [priors] Overview of priors implemented in \pkg{bage}
#' - [set_prior()] Specify prior for intercept,
#'   main effect, or interaction
#' - [set_var_sexgender()] Identify sex or gender variable in data
#'
#' @references
#' - For details of the construction of
#'   scaled SVDs see the
#'   [Mathematical Details](https://bayesiandemography.github.io/bage/articles/vig02_math.html)
#'   article
#'
#' @examples
#' SVD_AR1(HMD)
#' SVD_RW(HMD, n_comp = 2)
#' SVD_RW(HMD, df = 4)
#' SVD_DRW(HMD, df = 4)
#' SVD_RW2(HMD, indep = FALSE)
#' SVD_Lin(HMD, s = 0)
#' @export
SVD_AR <- function(ssvd,
                   v = NULL,
                   n_comp = 3,
                   indep = TRUE,
                   n_coef = 2,
                   s = 1,
                   shape1 = 5,
                   shape2 = 5,
                   con = c("none", "by")) {
  nm_ssvd <- deparse1(substitute(ssvd))
  check_is_ssvd(x = ssvd, nm_x = "ssvd")
  check_v_ssvd(v = v, ssvd = ssvd, nm_ssvd = nm_ssvd)
  check_n_comp_svd(n_comp = n_comp, ssvd = ssvd)
  n_comp <- as.integer(n_comp)
  check_flag(x = indep, nm_x = "indep")
  check_n(n = n_coef, nm_n = "n_coef")
  check_scale(x = s, nm_x = "s", zero_ok = FALSE)
  check_scale(shape1, nm_x = "shape1", zero_ok = FALSE)
  check_scale(shape2, nm_x = "shape2", zero_ok = FALSE)
  n_coef <- as.integer(n_coef)
  scale <- as.double(s)
  shape1 <- as.double(shape1)
  shape2 <- as.double(shape2)
  con <- match.arg(con)
  new_bage_prior_svd_ar(ssvd = ssvd,
                        v = v,
                        nm_ssvd = nm_ssvd,
                        n_comp = n_comp,
                        indep = indep,
                        n_coef = n_coef,
                        shape1 = shape1,
                        shape2 = shape2,
                        min = -1,
                        max = 1,
                        scale = scale,
                        con = con,
                        nm = "SVD_AR")
}

## HAS_TESTS
#' @rdname SVD_AR
#' @export
SVD_AR1 <- function(ssvd,
                    v = NULL,
                    n_comp = 3,
                    indep = TRUE,
                    min = 0.8,
                    max = 0.98,
                    s = 1,
                    shape1 = 5,
                    shape2 = 5,
                    con = c("none", "by")) {
  nm_ssvd <- deparse1(substitute(ssvd))
  check_is_ssvd(x = ssvd, nm_x = "ssvd")
  check_v_ssvd(v = v, ssvd = ssvd, nm_ssvd = nm_ssvd)
  check_n_comp_svd(n_comp = n_comp, ssvd = ssvd)
  n_comp <- as.integer(n_comp)
  check_flag(x = indep, nm_x = "indep")
  check_min_max_ar(min = min, max = max)
  check_scale(s, nm_x = "s", zero_ok = FALSE)
  check_scale(shape1, nm_x = "shape1", zero_ok = FALSE)
  check_scale(shape2, nm_x = "shape2", zero_ok = FALSE)
  con <- match.arg(con)
  min <- as.double(min)
  max <- as.double(max)
  scale <- as.double(s)
  shape1 <- as.double(shape1)
  shape2 <- as.double(shape2)
  new_bage_prior_svd_ar(ssvd = ssvd,
                        v = v,
                        nm_ssvd = nm_ssvd,
                        n_comp = n_comp,
                        indep = indep,
                        n_coef = 1L,
                        shape1 = shape1,
                        shape2 = shape2,
                        min = min,
                        max = max,
                        scale = scale,
                        con = con,
                        nm = "SVD_AR1")
}

#' @rdname SVD_AR
#' @export
SVD_DRW <- function(ssvd,
                    v = NULL,
                    n_comp = 3,
                    indep = TRUE,
                    s = 1,
                    sd = 1,
                    min = 0.8,
                    max = 0.98,
                    shape1 = 5,
                    shape2 = 5,
                    con = c("none", "by"),
                    df = NULL) {
  nm_ssvd <- deparse1(substitute(ssvd))
  check_is_ssvd(x = ssvd, nm_x = "ssvd")
  check_v_ssvd(v = v, ssvd = ssvd, nm_ssvd = nm_ssvd)
  check_n_comp_svd(n_comp = n_comp, ssvd = ssvd)
  n_comp <- as.integer(n_comp)
  check_flag(x = indep, nm_x = "indep")
  check_scale(s, nm_x = "s", zero_ok = FALSE)
  check_scale(sd, nm_x = "sd", zero_ok = TRUE)
  check_min_max_ar(min = min, max = max)
  check_scale(shape1, nm_x = "shape1", zero_ok = FALSE)
  check_scale(shape2, nm_x = "shape2", zero_ok = FALSE)
  check_df(df, nm_x = "df")
  con <- match.arg(con)
  scale <- as.double(s)
  sd <- as.double(sd)
  min <- as.double(min)
  max <- as.double(max)
  shape1 <- as.double(shape1)
  shape2 <- as.double(shape2)
  if (!is.null(df))
    df <- as.double(df)
  if (sd > 0)
    new_bage_prior_svd_drwrandom(ssvd = ssvd,
                                 v = v,
                                 nm_ssvd = nm_ssvd,
                                 n_comp = n_comp,
                                 indep = indep,
                                 scale = scale,
                                 sd = sd,
                                 shape1 = shape1,
                                 shape2 = shape2,
                                 min = min,
                                 max = max,
                                 con = con,
                                 df = df)
  else
    new_bage_prior_svd_drwzero(ssvd = ssvd,
                               v = v,
                               nm_ssvd = nm_ssvd,
                               n_comp = n_comp,
                               indep = indep,
                               scale = scale,
                               shape1 = shape1,
                               shape2 = shape2,
                               min = min,
                               max = max,
                               con = con,
                               df = df)
}

## HAS_TESTS
#' @rdname SVD_AR
#' @export
SVD_DRW2 <- function(ssvd,
                     v = NULL,
                     n_comp = 3,
                     indep = TRUE,
                     s = 1,
                     sd = 1,
                     sd_slope = 1,
                     min = 0.8,
                     max = 0.98,
                     shape1 = 5,
                     shape2 = 5,
                     con = c("none", "by"),
                     df = NULL) {
  nm_ssvd <- deparse1(substitute(ssvd))
  check_is_ssvd(x = ssvd, nm_x = "ssvd")
  check_v_ssvd(v = v, ssvd = ssvd, nm_ssvd = nm_ssvd)
  check_n_comp_svd(n_comp = n_comp, ssvd = ssvd)
  n_comp <- as.integer(n_comp)
  check_flag(x = indep, nm_x = "indep")
  check_scale(s, nm_x = "s", zero_ok = FALSE)
  check_scale(sd, nm_x = "sd", zero_ok = TRUE)
  check_scale(sd_slope, nm_x = "sd_slope", zero_ok = FALSE)
  check_min_max_ar(min = min, max = max)
  check_scale(shape1, nm_x = "shape1", zero_ok = FALSE)
  check_scale(shape2, nm_x = "shape2", zero_ok = FALSE)
  check_df(df, nm_x = "df")
  con <- match.arg(con)
  scale <- as.double(s)
  sd <- as.double(sd)
  sd_slope <- as.double(sd_slope)
  min <- as.double(min)
  max <- as.double(max)
  shape1 <- as.double(shape1)
  shape2 <- as.double(shape2)
  if (!is.null(df))
    df <- as.double(df)
  if (sd > 0)
    new_bage_prior_svd_drw2random(ssvd = ssvd,
                                  v = v,
                                  nm_ssvd = nm_ssvd,
                                  n_comp = n_comp,
                                  indep = indep,
                                  scale = scale,
                                  sd = sd,
                                  sd_slope = sd_slope,
                                  shape1 = shape1,
                                  shape2 = shape2,
                                  min = min,
                                  max = max,
                                  con = con,
                                  df = df)
  else
    new_bage_prior_svd_drw2zero(ssvd = ssvd,
                                v = v,
                                nm_ssvd = nm_ssvd,
                                n_comp = n_comp,
                                indep = indep,
                                scale = scale,
                                sd_slope = sd_slope,
                                shape1 = shape1,
                                shape2 = shape2,
                                min = min,
                                max = max,
                                con = con,
                                df = df)
}

## HAS_TESTS
#' @rdname SVD_AR
#' @export
SVD_Lin <- function(ssvd,
                    v = NULL,
                    n_comp = 3,
                    indep = TRUE,
                    s = 1,
                    mean_slope = 0,
                    sd_slope = 1,
                    con = c("none", "by")) {
  nm_ssvd <- deparse1(substitute(ssvd))
  check_is_ssvd(x = ssvd, nm_x = "ssvd")
  check_v_ssvd(v = v, ssvd = ssvd, nm_ssvd = nm_ssvd)
  check_n_comp_svd(n_comp = n_comp, ssvd = ssvd)
  n_comp <- as.integer(n_comp)
  check_flag(x = indep, nm_x = "indep")
  check_scale(s, nm_x = "s", zero_ok = TRUE)
  check_number(mean_slope, nm_x = "mean_slope")
  check_scale(sd_slope, nm_x = "sd_slope", zero_ok = FALSE)
  con <- match.arg(con)
  scale <- as.double(s)
  mean_slope <- as.double(mean_slope)
  sd_slope <- as.double(sd_slope)
  if (isTRUE(all.equal(scale, 0)))
    new_bage_prior_svd_linex(ssvd = ssvd,
                             v = v,
                             nm_ssvd = nm_ssvd,
                             n_comp = n_comp,
                             indep = indep,
                             mean_slope = mean_slope,
                             sd_slope = sd_slope,
                             con = con)
  else
    new_bage_prior_svd_lin(ssvd = ssvd,
                           v = v,
                           nm_ssvd = nm_ssvd,
                           n_comp = n_comp,
                           indep = indep,
                           scale = scale,
                           mean_slope = mean_slope,
                           sd_slope = sd_slope,
                           con = con)
}

## HAS_TESTS
#' @rdname SVD_AR
#' @export
SVD_RW <- function(ssvd,
                   v = NULL,
                   n_comp = 3,
                   indep = TRUE,
                   s = 1,
                   sd = 1,
                   con = c("none", "by"),
                   df = NULL) {
  nm_ssvd <- deparse1(substitute(ssvd))
  check_is_ssvd(x = ssvd, nm_x = "ssvd")
  check_v_ssvd(v = v, ssvd = ssvd, nm_ssvd = nm_ssvd)
  check_n_comp_svd(n_comp = n_comp, ssvd = ssvd)
  n_comp <- as.integer(n_comp)
  check_flag(x = indep, nm_x = "indep")
  check_scale(s, nm_x = "s", zero_ok = FALSE)
  check_scale(sd, nm_x = "sd", zero_ok = TRUE)
  check_df(df, nm_x = "df")
  con <- match.arg(con)
  scale <- as.double(s)
  sd <- as.double(sd)
  if (!is.null(df))
    df <- as.double(df)
  if (sd > 0)
    new_bage_prior_svd_rwrandom(ssvd = ssvd,
                                v = v,
                                nm_ssvd = nm_ssvd,
                                n_comp = n_comp,
                                indep = indep,
                                scale = scale,
                                sd = sd,
                                con = con,
                                df = df)
  else
    new_bage_prior_svd_rwzero(ssvd = ssvd,
                              v = v,
                              nm_ssvd = nm_ssvd,
                              n_comp = n_comp,
                              indep = indep,
                              scale = scale,
                              con = con,
                              df = df)
}

## HAS_TESTS
#' @rdname SVD_AR
#' @export
SVD_RW2 <- function(ssvd,
                    v = NULL,
                    n_comp = 3,
                    indep = TRUE,
                    s = 1,
                    sd = 1,
                    sd_slope = 1,
                    con = c("none", "by"),
                    df = NULL) {
  nm_ssvd <- deparse1(substitute(ssvd))
  check_is_ssvd(x = ssvd, nm_x = "ssvd")
  check_v_ssvd(v = v, ssvd = ssvd, nm_ssvd = nm_ssvd)
  check_n_comp_svd(n_comp = n_comp, ssvd = ssvd)
  n_comp <- as.integer(n_comp)
  check_flag(x = indep, nm_x = "indep")
  check_scale(s, nm_x = "s", zero_ok = FALSE)
  check_scale(sd, nm_x = "sd", zero_ok = TRUE)
  check_scale(sd_slope, nm_x = "sd_slope", zero_ok = FALSE)
  check_df(df, nm_x = "df")
  con <- match.arg(con)
  scale <- as.double(s)
  sd <- as.double(sd)
  sd_slope <- as.double(sd_slope)
  if (!is.null(df))
    df <- as.double(df)
  if (sd > 0)
    new_bage_prior_svd_rw2random(ssvd = ssvd,
                                 v = v,
                                 nm_ssvd = nm_ssvd,
                                 n_comp = n_comp,
                                 indep = indep,
                                 scale = scale,
                                 sd = sd,
                                 sd_slope = sd_slope,
                                 con = con,
                                 df = df)
  else
    new_bage_prior_svd_rw2zero(ssvd = ssvd,
                               v = v,
                               nm_ssvd = nm_ssvd,
                               n_comp = n_comp,
                               indep = indep,
                               scale = scale,
                               sd_slope = sd_slope,
                               con = con,
                               df = df)
}


## Internal constructors ------------------------------------------------------

## Assume that inputs are all correct.
## (Checking is done by user-visible functions.)

## 'i_prior' is the index number for the prior. 
## It is *very* important that this be 
## consistent with value used by function
## 'logpost' in src/bage.cpp
##
## 'const' is a vector of doubles holding constants
## used in calculation of log-posterior.
## We cannot pass a zero-length vector to TMB,
## so when there are no constants, we use single 0.
##
## 'specific' is a general list of objects
## contained in this prior


## HAS_TESTS
new_bage_prior_ar <- function(n_coef,
                              shape1,
                              shape2,
                              min,
                              max,
                              scale,
                              nm,
                              along,
                              con) {
  ans <- list(i_prior = 1L,
              const = c(shape1 = shape1,
                        shape2 = shape2,
                        min = min,
                        max = max,
                        scale = scale),
              specific = list(n_coef = n_coef,
                              shape1 = shape1,
                              shape2 = shape2,
                              min = min,
                              max = max,
                              scale = scale,
                              along = along,
                              con = con,
                              nm = nm))
  class(ans) <- c("bage_prior_ar", "bage_prior")
  ans
}


## HAS_TESTS
new_bage_prior_drwrandom <- function(scale,
                                     sd,
                                     shape1,
                                     shape2,
                                     min,
                                     max,
                                     along,
                                     con,
                                     df) {
  ans <- list(i_prior = 28L,
              specific = list(scale = scale,
                              sd = sd,
                              shape1 = shape1,
                              shape2 = shape2,
                              min = min,
                              max = max,
                              along = along,
                              con = con,
                              df = df))
  class(ans) <- c("bage_prior_drwrandom", "bage_prior")
  ans
}

## HAS_TESTS
new_bage_prior_drwzero <- function(scale,
                                   shape1,
                                   shape2,
                                   min,
                                   max,
                                   along,
                                   con,
                                   df) {
  ans <- list(i_prior = 27L,
              specific = list(scale = scale,
                              shape1 = shape1,
                              shape2 = shape2,
                              min = min,
                              max = max,
                              along = along,
                              con = con,
                              df = df))
  class(ans) <- c("bage_prior_drwzero", "bage_prior")
  ans
}

## HAS_TESTS
new_bage_prior_drw2random <- function(scale,
                                      sd,
                                      sd_slope,
                                      shape1,
                                      shape2,
                                      min,
                                      max,
                                      along,
                                      con,
                                      df) {
  ans <- list(i_prior = 30L,
              specific = list(scale = scale,
                              sd = sd,
                              sd_slope = sd_slope,
                              shape1 = shape1,
                              shape2 = shape2,
                              min = min,
                              max = max,
                              along = along,
                              con = con,
                              df = df))
  class(ans) <- c("bage_prior_drw2random", "bage_prior")
  ans
}

## HAS_TESTS
new_bage_prior_drw2zero <- function(scale,
                                    sd_slope,
                                    shape1,
                                    shape2,
                                    min,
                                    max,
                                    along,
                                    con,
                                    df) {
  ans <- list(i_prior = 29L,
              specific = list(scale = scale,
                              sd_slope = sd_slope,
                              shape1 = shape1,
                              shape2 = shape2,
                              min = min,
                              max = max,
                              along = along,
                              con = con,
                              df = df))
  class(ans) <- c("bage_prior_drw2zero", "bage_prior")
  ans
}

## HAS_TESTS
new_bage_prior_known <- function(values) {
    ans <- list(i_prior = 0L,
                const = 0, ## not used
                specific = list(values = values))
    class(ans) <- c("bage_prior_known", "bage_prior")
    ans
}

## HAS_TESTS
new_bage_prior_lin <- function(scale,
                               mean_slope,
                               sd_slope,
                               along,
                               con) {
    ans <- list(i_prior = 2L,
                const = c(scale = scale,
                          mean_slope = mean_slope,
                          sd_slope = sd_slope),
                specific = list(scale = scale,
                                mean_slope = mean_slope,
                                sd_slope = sd_slope,
                                along = along,
                                con = con))
    class(ans) <- c("bage_prior_lin", "bage_prior")
    ans
}

## HAS_TESTS
new_bage_prior_linar <- function(n_coef,
                                 mean_slope,
                                 sd_slope,
                                 shape1,
                                 shape2,
                                 min,
                                 max,
                                 scale,
                                 along,
                                 con,
                                 nm) {
  ans <- list(i_prior = 3L,
              const = c(mean_slope = mean_slope,
                        sd_slope = sd_slope,
                        shape1 = shape1,
                        shape2 = shape2,
                        min = min,
                        max = max,
                        scale = scale),
              specific = list(n_coef = n_coef,
                              mean_slope = mean_slope,
                              sd_slope = sd_slope,
                              shape1 = shape1,
                              shape2 = shape2,
                              min = min,
                              max = max,
                              scale = scale,
                              along = along,
                              con = con,
                              nm = nm))
  class(ans) <- c("bage_prior_linar", "bage_prior")
  ans
}

## HAS_TESTS
new_bage_prior_linex <- function(mean_slope,
                                 sd_slope,
                                 along,
                                 con) {
  ans <- list(i_prior = 17L,
              const = c(mean_slope = mean_slope,
                        sd_slope = sd_slope),
              specific = list(mean_slope = mean_slope,
                              sd_slope = sd_slope,
                              along = along,
                              con = con))
  class(ans) <- c("bage_prior_linex", "bage_prior")
  ans
}

## HAS_TESTS
new_bage_prior_norm <- function(scale) {
    ans <- list(i_prior = 4L,
                const = c(scale = scale),
                specific = list(scale = scale))
    class(ans) <- c("bage_prior_norm", "bage_prior")
    ans
}

## HAS_TESTS
new_bage_prior_normfixed <- function(sd) {
    ans <- list(i_prior = 5L,
                const = c(sd = sd),
                specific = list(sd = sd))
    class(ans) <- c("bage_prior_normfixed", "bage_prior")
    ans
}



## HAS_TESTS
new_bage_prior_rwrandom <- function(scale,
                                    sd,
                                    along,
                                    con,
                                    df) {
  ans <- list(i_prior = 19L,
              specific = list(scale = scale,
                              sd = sd,
                              along = along,
                              con = con,
                              df = df))
  class(ans) <- c("bage_prior_rwrandom", "bage_prior")
  ans
}

## HAS_TESTS
new_bage_prior_rwrandomseasfix <- function(n_seas,
                                           sd_seas,
                                           scale,
                                           sd,
                                           along,
                                           con,
                                           df) {
  ans <- list(i_prior = 20L,
              specific = list(n_seas = n_seas, ## put season-related quantities at beginning
                              sd_seas = sd_seas,
                              scale = scale,
                              sd = sd,
                              along = along,
                              con = con,
                              df = df))
  class(ans) <- c("bage_prior_rwrandomseasfix", "bage_prior")
  ans
}

## HAS_TESTS
new_bage_prior_rwrandomseasvary <- function(n_seas,
                                            scale_seas,
                                            sd_seas,
                                            scale,
                                            sd,
                                            along,
                                            con,
                                            df) {
  ans <- list(i_prior = 21L,
              specific = list(n_seas = n_seas, ## put season-related quantities at beginning
                              scale_seas = scale_seas,
                              sd_seas = sd_seas,
                              scale = scale,
                              sd = sd,
                              along = along,
                              con = con,
                              df = df))
  class(ans) <- c("bage_prior_rwrandomseasvary", "bage_prior")
  ans
}

## HAS_TESTS
new_bage_prior_rwzero <- function(scale,
                                  along,
                                  con,
                                  df) {
  ans <- list(i_prior = 6L,
              specific = list(scale = scale,
                              along = along,
                              con = con,
                              df = df))
  class(ans) <- c("bage_prior_rwzero", "bage_prior")
  ans
}

## HAS_TESTS
new_bage_prior_rwzeroseasfix <- function(n_seas,
                                         sd_seas,
                                         scale,
                                         along,
                                         con,
                                         df) {
  ans <- list(i_prior = 10L,
              specific = list(n_seas = n_seas, ## put season-related quantities at beginning
                              sd_seas = sd_seas,
                              scale = scale,
                              along = along,
                              con = con,
                              df = df))
  class(ans) <- c("bage_prior_rwzeroseasfix", "bage_prior")
  ans
}

## HAS_TESTS
new_bage_prior_rwzeroseasvary <- function(n_seas,
                                          scale_seas,
                                          sd_seas,
                                          scale,
                                          along,
                                          con,
                                          df) {
  ans <- list(i_prior = 11L,
              specific = list(n_seas = n_seas, ## put season-related quantities at beginning
                              scale_seas = scale_seas,
                              sd_seas = sd_seas,
                              scale = scale,
                              along = along,
                              con = con,
                              df = df))
  class(ans) <- c("bage_prior_rwzeroseasvary", "bage_prior")
  ans
}


## HAS_TESTS
new_bage_prior_rw2infant <- function(scale,
                                     sd_slope,
                                     con,
                                     df) {
    ans <- list(i_prior = 18L,
                specific = list(scale = scale,
                                sd_slope = sd_slope,
                                along = NULL,
                                con = con,
                                df = df))
    class(ans) <- c("bage_prior_rw2infant", "bage_prior")
    ans
}

## HAS_TESTS
new_bage_prior_rw2random <- function(scale,
                                     sd,
                                     sd_slope,
                                     along,
                                     con,
                                     df) {
  ans <- list(i_prior = 22L,
              specific = list(scale = scale,
                              sd = sd,
                              sd_slope = sd_slope,
                              along = along,
                              con = con,
                              df = df))
  class(ans) <- c("bage_prior_rw2random", "bage_prior")
  ans
}

## HAS_TESTS
new_bage_prior_rw2randomar <- function(scale_rw,
                                       sd,
                                       sd_slope,
                                       n_coef,
                                       shape1,
                                       shape2,
                                       min,
                                       max,
                                       scale_ar,
                                       along,
                                       con,
                                       nm,
                                       df) {
  ans <- list(i_prior = 37L,
              specific = list(scale_rw = scale_rw,
                              sd = sd,
                              sd_slope = sd_slope,
                              n_coef = n_coef,
                              shape1 = shape1,
                              shape2 = shape2,
                              min = min,
                              max = max,
                              scale_ar = scale_ar,
                              along = along,
                              con = con,
                              nm = nm,
                              df = df))
  class(ans) <- c("bage_prior_rw2randomar", "bage_prior")
  ans
}


## HAS_TESTS
new_bage_prior_rw2randomseasfix <- function(n_seas,
                                            sd_seas,
                                            scale,
                                            sd,
                                            sd_slope,
                                            along,
                                            con,
                                            df) {
  ans <- list(i_prior = 23L,
              specific = list(n_seas = n_seas, ## put season-related quantities at beginning
                              sd_seas = sd_seas,
                              scale = scale,
                              sd = sd,
                              sd_slope = sd_slope,
                              along = along,
                              con = con,
                              df = df))
  class(ans) <- c("bage_prior_rw2randomseasfix", "bage_prior")
  ans
}

## HAS_TESTS
new_bage_prior_rw2randomseasvary <- function(n_seas,
                                             scale_seas,
                                             sd_seas,
                                             scale,
                                             sd,
                                             sd_slope,
                                             along,
                                             con,
                                             df) {
  ans <- list(i_prior = 24L,
              specific = list(n_seas = n_seas, ## put season-related quantities at beginning
                              scale_seas = scale_seas,
                              sd_seas = sd_seas,
                              scale = scale,
                              sd = sd,
                              sd_slope = sd_slope,
                              along = along,
                              con = con,
                              df = df))
  class(ans) <- c("bage_prior_rw2randomseasvary", "bage_prior")
  ans
}

## HAS_TESTS
new_bage_prior_rw2zero <- function(scale,
                                   sd_slope,
                                   along,
                                   con,
                                   df) {
  ans <- list(i_prior = 7L,
              specific = list(scale = scale,
                              sd_slope = sd_slope,
                              along = along,
                              con = con,
                              df = df))
  class(ans) <- c("bage_prior_rw2zero", "bage_prior")
  ans
}


## NO_TESTS
new_bage_prior_rw2zeroar <- function(scale_rw,
                                     sd_slope,
                                     n_coef,
                                     shape1,
                                     shape2,
                                     min,
                                     max,
                                     scale_ar,
                                     along,
                                     con,
                                     nm,
                                     df) {
  ans <- list(i_prior = 38L,
              specific = list(scale_rw = scale_rw,
                              sd_slope = sd_slope,
                              n_coef = n_coef,
                              shape1 = shape1,
                              shape2 = shape2,
                              min = min,
                              max = max,
                              scale_ar = scale_ar,
                              along = along,
                              con = con,
                              nm = nm,
                              df = df))
  class(ans) <- c("bage_prior_rw2zeroar", "bage_prior")
  ans
}


## HAS_TESTS
new_bage_prior_rw2zeroseasfix <- function(n_seas,
                                          sd_seas,
                                          scale,
                                          sd_slope,
                                          along,
                                          con,
                                          df) {
  ans <- list(i_prior = 12L,
              specific = list(n_seas = n_seas, ## put season-related quantities at beginning
                              sd_seas = sd_seas,
                              scale = scale,
                              sd_slope = sd_slope,
                              along = along,
                              con = con,
                              df = df))
  class(ans) <- c("bage_prior_rw2zeroseasfix", "bage_prior")
  ans
}

## HAS_TESTS
new_bage_prior_rw2zeroseasvary <- function(n_seas,
                                           scale_seas,
                                           sd_seas,
                                           scale,
                                           sd_slope,
                                           along,
                                           con,
                                           df) {
  ans <- list(i_prior = 13L,
              specific = list(n_seas = n_seas, ## put season-related quantities at beginning
                              scale_seas = scale_seas,
                              sd_seas = sd_seas,
                              scale = scale,
                              sd_slope = sd_slope,
                              along = along,
                              con = con,
                              df = df))
  class(ans) <- c("bage_prior_rw2zeroseasvary", "bage_prior")
  ans
}

## HAS_TESTS
new_bage_prior_spline <- function(n_comp,
                                  scale,
                                  sd,
                                  sd_slope,
                                  along,
                                  con) {
    ans <- list(i_prior = 8L,
                const = c(scale = scale,
                          sd = sd,
                          sd_slope = sd_slope),
                specific = list(n_comp = n_comp,
                                scale = scale,
                                sd = sd,
                                sd_slope = sd_slope,
                                along = along,
                                con = con))
    class(ans) <- c("bage_prior_spline", "bage_prior")
    ans
}

## HAS_TESTS
new_bage_prior_svd <- function(ssvd,
                               v,
                               nm_ssvd,
                               n_comp,
                               indep) {
    ans <- list(i_prior = 9L,
                const = 0, ## not used
                specific = list(ssvd = ssvd,
                                v = v,
                                nm_ssvd = nm_ssvd,
                                n_comp = n_comp,
                                indep = indep))
    class(ans) <- c("bage_prior_svd", "bage_prior")
    ans
}

## HAS_TESTS
new_bage_prior_svd_ar <- function(ssvd,
                                  v,
                                  nm_ssvd,
                                  n_comp,
                                  indep,
                                  n_coef,
                                  scale,
                                  shape1,
                                  shape2,
                                  min,
                                  max,
                                  con,
                                  nm) {
  ans <- list(i_prior = 14L,
              const = c(shape1 = shape1,
                        shape2 = shape2,
                        min = min,
                        max = max,
                        scale = scale),
              specific = list(ssvd = ssvd,
                              v = v,
                              nm_ssvd = nm_ssvd,
                              n_comp = n_comp,
                              indep = indep,
                              n_coef = n_coef,
                              shape1 = shape1,
                              shape2 = shape2,
                              min = min,
                              max = max,
                              scale = scale,
                              along = NULL,
                              con = con,
                              nm = nm))
  class(ans) <- c("bage_prior_svd_ar", "bage_prior")
  ans
}

## HAS_TESTS
new_bage_prior_svd_drwrandom <- function(ssvd,
                                         v,
                                         nm_ssvd,
                                         n_comp,
                                         indep,
                                         scale,
                                         sd,
                                         shape1,
                                         shape2,
                                         min,
                                         max,
                                         con,
                                         df) {
  ans <- list(i_prior = 33L,
              specific = list(ssvd = ssvd,
                              v = v,
                              nm_ssvd = nm_ssvd,
                              n_comp = n_comp,
                              indep = indep,
                              scale = scale,
                              sd = sd,
                              shape1 = shape1,
                              shape2 = shape2,
                              min = min,
                              max = max,
                              along = NULL,
                              con = con,
                              df = df))
  class(ans) <- c("bage_prior_svd_drwrandom", "bage_prior")
  ans
}

## HAS_TESTS
new_bage_prior_svd_drwzero <- function(ssvd,
                                       v,
                                       nm_ssvd,
                                       n_comp,
                                       indep,
                                       scale,
                                       shape1,
                                       shape2,
                                       min,
                                       max,
                                       con,
                                       df) {
  ans <- list(i_prior = 31L,
              specific = list(ssvd = ssvd,
                              v = v,
                              nm_ssvd = nm_ssvd,
                              n_comp = n_comp,
                              indep = indep,
                              scale = scale,
                              shape1 = shape1,
                              shape2 = shape2,
                              min = min,
                              max = max,
                              along = NULL,
                              con = con,
                              df = df))
  class(ans) <- c("bage_prior_svd_drwzero", "bage_prior")
  ans
}
 
## HAS_TESTS
new_bage_prior_svd_drw2random <- function(ssvd,
                                         v,
                                         nm_ssvd,
                                         n_comp,
                                         indep,
                                         scale,
                                         sd,
                                         sd_slope,
                                         shape1,
                                         shape2,
                                         min,
                                         max,
                                         con,
                                          df) {
  ans <- list(i_prior = 34L,
              specific = list(ssvd = ssvd,
                              v = v,
                              nm_ssvd = nm_ssvd,
                              n_comp = n_comp,
                              indep = indep,
                              scale = scale,
                              sd = sd,
                              sd_slope = sd_slope,
                              shape1 = shape1,
                              shape2 = shape2,
                              min = min,
                              max = max,
                              along = NULL,
                              con = con,
                              df = df))
  class(ans) <- c("bage_prior_svd_drw2random", "bage_prior")
  ans
}


## HAS_TESTS
new_bage_prior_svd_drw2zero <- function(ssvd,
                                        v,
                                        nm_ssvd,
                                        n_comp,
                                        indep,
                                        scale,
                                        sd_slope,
                                        shape1,
                                        shape2,
                                        min,
                                        max,
                                        con,
                                        df) {
  ans <- list(i_prior = 32L,
              specific = list(ssvd = ssvd,
                              v = v,
                              nm_ssvd = nm_ssvd,
                              n_comp = n_comp,
                              indep = indep,
                              scale = scale,
                              sd_slope = sd_slope,
                              shape1 = shape1,
                              shape2 = shape2,
                              min = min,
                              max = max,
                              along = NULL,
                              con = con,
                              df = df))
  class(ans) <- c("bage_prior_svd_drw2zero", "bage_prior")
  ans
}

## HAS_TESTS
new_bage_prior_svd_lin <- function(ssvd,
                                   v,
                                   nm_ssvd,
                                   n_comp,
                                   indep,
                                   scale,
                                   mean_slope,
                                   sd_slope,
                                   con) {
  ans <- list(i_prior = 36L,
              const = c(scale = scale,
                        mean_slope = mean_slope,
                        sd_slope = sd_slope),
              specific = list(ssvd = ssvd,
                              v = v,
                              nm_ssvd = nm_ssvd,
                              n_comp = n_comp,
                              indep = indep,
                              scale = scale,
                              mean_slope = mean_slope,
                              sd_slope = sd_slope,
                              along = NULL,
                              con = con))
  class(ans) <- c("bage_prior_svd_lin", "bage_prior")
  ans
}

## HAS_TESTS
new_bage_prior_svd_linex <- function(ssvd,
                                     v,
                                     nm_ssvd,
                                     n_comp,
                                     indep,
                                     mean_slope,
                                     sd_slope,
                                     con) {
  ans <- list(i_prior = 35L,
              const = c(mean_slope = mean_slope,
                        sd_slope = sd_slope),
              specific = list(ssvd = ssvd,
                              v = v,
                              nm_ssvd = nm_ssvd,
                              n_comp = n_comp,
                              indep = indep,
                              mean_slope = mean_slope,
                              sd_slope = sd_slope,
                              along = NULL,
                              con = con))
  class(ans) <- c("bage_prior_svd_linex", "bage_prior")
  ans
}

## HAS_TESTS
new_bage_prior_svd_rwrandom <- function(ssvd,
                                        v,
                                        nm_ssvd,
                                        n_comp,
                                        indep,
                                        scale,
                                        sd,
                                        con,
                                        df) {
  ans <- list(i_prior = 25L,
              specific = list(ssvd = ssvd,
                              v = v,
                              nm_ssvd = nm_ssvd,
                              n_comp = n_comp,
                              indep = indep,
                              scale = scale,
                              sd = sd,
                              along = NULL,
                              con = con,
                              df = df))
  class(ans) <- c("bage_prior_svd_rwrandom", "bage_prior")
  ans
}

## HAS_TESTS
new_bage_prior_svd_rwzero <- function(ssvd,
                                      v,
                                      nm_ssvd,
                                      n_comp,
                                      indep,
                                      scale,
                                      con,
                                      df) {
  ans <- list(i_prior = 15L,
              specific = list(ssvd = ssvd,
                              v = v,
                              nm_ssvd = nm_ssvd,
                              n_comp = n_comp,
                              indep = indep,
                              scale = scale,
                              along = NULL,
                              con = con,
                              df = df))
  class(ans) <- c("bage_prior_svd_rwzero", "bage_prior")
  ans
}


## HAS_TESTS
new_bage_prior_svd_rw2random <- function(ssvd,
                                         v,
                                         nm_ssvd,
                                         n_comp,
                                         indep,
                                         scale,
                                         sd,
                                         sd_slope,
                                         con,
                                         df) {
  ans <- list(i_prior = 26L,
              specific = list(ssvd = ssvd,
                              v = v,
                              nm_ssvd = nm_ssvd,
                              n_comp = n_comp,
                              indep = indep,
                              scale = scale,
                              sd = sd,
                              sd_slope = sd_slope,
                              along = NULL,
                              con = con,
                              df = df))
  class(ans) <- c("bage_prior_svd_rw2random", "bage_prior")
  ans
}

## HAS_TESTS
new_bage_prior_svd_rw2zero <- function(ssvd,
                                       v,
                                       nm_ssvd,
                                       n_comp,
                                       indep,
                                       scale,
                                       sd_slope,
                                       con,
                                       df) {
  ans <- list(i_prior = 16L,
              specific = list(ssvd = ssvd,
                              v = v,
                              nm_ssvd = nm_ssvd,
                              n_comp = n_comp,
                              indep = indep,
                              scale = scale,
                              sd_slope = sd_slope,
                              along = NULL,
                              con = con,
                              df = df))
  class(ans) <- c("bage_prior_svd_rw2zero", "bage_prior")
  ans
}
