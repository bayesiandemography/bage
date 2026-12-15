# Mathematical Details

## 1 Introduction

Specification document - a mathematical description of models used by
bage.

## 2 Input data

### 2.1 Raw data

The user supplies one row per observation. Each row contains an outcome:
a count of events, a count of people, or a measure on a continuous
variable such as income or expenditure. A Poisson model also has an
exposure, a binomial model a number of trials, and a normal model a
weight. If none of these is supplied, every row receives weight 1.

Each row is classified by one or more variables. The classifying
variables almost always include age, sex or gender, and time, and may
include further variables such as region, ethnicity, or education. Not
every combination of these variables needs to be present, and some
values may be missing. Section [2.2](#sec:data-proc) describes how the
rows are reduced to the cells used in the likelihood.

### 2.2 Processed data

The likelihood is evaluated on a processed version of the raw data.
Processing first removes rows, and in some models it then aggregates the
rows that remain. The cells that result are the cells \\i = 1, \cdots,
n\\ used in the rest of this document.

A row is removed when any of the following holds.

- The outcome is missing.
- The exposure, size, or weight is missing or is not positive. When none
  is supplied, every row has weight 1, and this condition removes no
  rows.
- A classifying variable in the model formula is missing.
- A variable in the covariate formula is missing.

Aggregation is then applied to a Poisson or binomial model with
dispersion set to 0, no data model, and no confidentialization. A model
that includes a data model or a confidentialization procedure is not
aggregated. A normal model is never aggregated, since aggregation would
discard the variation among rows within a cell, which is information
about the dispersion.

Rows are aggregated when they have the same value of every classifying
variable in the model formula and every variable in the covariate
formula. Those variables are unchanged by the aggregation. Within a
group of \\D\\ such rows, the outcome and the exposure, size, or weight
are combined as follows.

In a Poisson model with a supplied exposure,

\\\begin{align} y^{\text{new}} &= \sum\_{i=1}^D y_i^{\text{old}}, \\
w^{\text{new}} &= \sum\_{i=1}^D w_i^{\text{old}}. \end{align}\\

In a Poisson model with no supplied exposure, the outcome is summed in
the same way and the exposure of the aggregated cell is 1.

In a binomial model,

\\\begin{align} y^{\text{new}} &= \sum\_{i=1}^D y_i^{\text{old}}, \\
w^{\text{new}} &= \sum\_{i=1}^D w_i^{\text{old}}. \end{align}\\

## 3 Models

### 3.1 Poisson likelihood

Let \\y_i\\ be a count of events in cell \\i = 1, \cdots, n\\ and let
\\w_i\\ be the corresponding exposure, with the possibility that \\w_i
\equiv 1\\. The cells, outcomes, and exposures are those of the
processed data (Section [2.2](#sec:data-proc)), formed from the raw data
(Section [2.1](#sec:data-raw)). The likelihood under the Poisson model
is then \\\begin{align} y_i & \sim \text{Poisson}(\gamma_i w_i)
\tag{3.1} \\ \gamma_i & \sim \text{Gamma}\left(\xi^{-1}, (\mu_i
\xi)^{-1}\right), \tag{3.2} \end{align}\\ using the shape-rates
parameterisation of the Gamma distribution. Parameter \\\xi\\ governs
dispersion, with \\\begin{equation} \text{var}(\gamma_i \mid \mu_i, \xi)
= \xi \mu_i^2 \end{equation}\\ and \\\begin{equation} \text{var}(y_i
\mid \mu_i, \xi, w_i) = (1 + \xi \mu_i w_i ) \times \mu_i w_i.
\end{equation}\\ We allow \\\xi\\ to equal 0, in which case the model
reduces to \\\begin{equation} y_i \sim \text{Poisson}(\mu_i w_i).
\end{equation}\\

For \\\xi \> 0\\, Equations [(3.1)](#eq:lik-pois-1) and
[(3.2)](#eq:lik-pois-2) are equivalent to \\\begin{equation} y_i \sim
\text{NegBinom}\left(\xi^{-1}, \[1 + \mu_i w_i \xi\]^{-1}\right)
\end{equation}\\ (Norton et al. 2018; Simpson 2022). This is the format
we use internally for estimation. When values for \\\gamma_i\\ are
needed, we generate them on the fly, using the fact that
\\\begin{equation} \gamma_i \mid y_i, w_i, \mu_i, \xi \sim
\text{Gamma}\left(y_i + \xi^{-1}, w_i + (\xi \mu_i)^{-1}\right).
\end{equation}\\

### 3.2 Binomial likelihood

Here \\y_i\\ is the number of successes and \\w_i\\ is the number of
trials, for the processed cells of Section [2.2](#sec:data-proc). The
likelihood under the binomial model is \\\begin{align} y_i & \sim
\text{Binomial}(w_i, \gamma_i) \tag{3.3} \\ \gamma_i & \sim
\text{Beta}\left(\xi^{-1} \mu_i, \xi^{-1}(1 - \mu_i)\right). \tag{3.4}
\end{align}\\ Parameter \\\xi\\ again governs dispersion, with
\\\begin{equation} \text{var}(\gamma_i \mid \mu_i, \xi) = \frac{\xi}{1 +
\xi} \times \mu_i (1 -\mu_i) \end{equation}\\ and \\\begin{equation}
\text{var}(y_i \mid w_i, \mu_i, \xi) = \frac{\xi w_i + 1}{\xi + 1}
\times w_i \mu_i (1 - \mu_i). \end{equation}\\

We allow \\\xi\\ to equal 0, in which case the model reduces to
\\\begin{equation} y_i \sim \text{Binom}(w_i, \mu_i). \end{equation}\\
Equations [(3.3)](#eq:lik-binom-1) and [(3.4)](#eq:lik-binom-2) are
equivalent to \\\begin{equation} y_i \sim \text{BetaBinom}\left(w_i,
\xi^{-1} \mu_i, \xi^{-1} (1 - \mu_i) \right), \end{equation}\\ which is
what we use internally. Values for \\\gamma_i\\ can be generated using
\\\begin{equation} \gamma_i \mid y_i, w_i, \mu_i, \xi \sim
\text{Beta}\left(y_i + \xi^{-1} \mu_i, w_i - y_i + \xi^{-1}(1-\mu_i)
\right). \end{equation}\\

### 3.3 Normal likelihood

Here \\y_i\\ is the outcome and \\w_i\\ is the weight, for the \\n\\
processed cells of Section [2.2](#sec:data-proc). The normal model is
\\\begin{align} y_i & \sim \text{N}(\gamma_i, w_i^{-1} \sigma^2) \\
\gamma_i & = \bar{y} + s \mu_i \\ \sigma^2 & = \bar{w} s^2 \xi^2
\end{align}\\ where \\\begin{align} \bar{y} & = \frac{\sum\_{i=1}^n
y_i}{n} \\ s & = \sqrt{\frac{\sum\_{i=1}^n (y_i - \bar{y})^2}{n-1}} \\
\bar{w} & = \frac{\sum\_{i=1}^n w_i}{n}. \end{align}\\

Mean \\\mu_i\\ and standard deviation \\\xi\\ are on a scale defined by
standardized versions of \\y_i\\ and \\w_i\\. Standardizing allows us to
apply the same priors as we use for the Poisson and binomial models.

## 4 Model for prior means

Let \\\pmb{\mu} = (\mu_1, \cdots, \mu_n)^{\top}\\, where \\n\\ is the
number of processed cells (Section [2.2](#sec:data-proc)). Our model for
\\\pmb{\mu}\\ is \\\begin{equation} g(\pmb{\mu}) = \sum\_{m=0}^{M}
\pmb{X}^{(m)} \pmb{\beta}^{(m)} + \pmb{Z} \pmb{\zeta} \tag{4.1}
\end{equation}\\ where

- \\g\\ is \\\log\\ for a Poisson likelihood, \\\text{logit}\\ for a
  Binomial likelihood, and the identity function for a Normal
  likelihood;
- \\\beta^{(0)}\\ is an intercept;
- \\\pmb{\beta}^{(m)}\\, \\m=1,\cdots,M\\ is a vector with \\J_m\\
  elements describing a main effect or interaction formed from the
  dimensions of data \\\pmb{y}\\;
- \\\pmb{X}^{(m)}\\ is an \\n \times J_m\\ matrix of 1s and 0s, the
  \\i\\th row of which picks out the element of \\\pmb{\beta}^{(m)}\\
  that is used with cell \\i\\;
- \\\pmb{Z}\\ is an \\n \times P\\ matrix of covariates; and
- \\\pmb{\zeta}\\ is a coefficient vector with \\P\\ elements.

## 5 Priors for Intercept, Main Effects, and Interactions

### 5.1 General features

#### 5.1.1 ‘Along’ and ‘by’ dimensions

Each \\\pmb{\beta}^{(m)}\\, \\m \> 0\\, can be a main effect, involving
a single dimension, or an interaction, involving two or more dimensions.
Some priors, when applied to an interaction, treat one dimension,
referred to as the ‘along’ dimension, differently from the remaining
dimensions, referred to as ‘by’ dimensions. A random walk prior (Section
[5.4](#sec:pr-rw)), for instance, consists of an independent random walk
along the ‘along’ dimension, within each combination of the ‘by’
dimensions.

We use \\v = 1, \cdots, V_m\\ to denote position within the ‘along’
dimension, and \\u = 1, \cdots, U_m\\ to denote position within a
classification formed by the ‘by’ dimensions. \\U_m = \prod_k d_k\\,
where \\d_k\\ is the number of elements in the \\k\\th ‘by’ variable. If
the term has no ‘by’ variable, \\U_m = 1\\. The index \\u\\ runs over
all \\U_m\\ combinations. Sum-to-zero constraints (Section
[5.1.2](#sec:constraints)) reduce the number of free parameters and
leave this index unchanged.

If a prior involves an ‘along’ dimension but the user does not specify
one, the procedure for choosing a dimension is as follows:

- if the term involves time, use the time dimension;
- otherwise, if the term involves age, use the age dimension;
- otherwise, raise an error asking the user to explicitly specify a
  dimension.

#### 5.1.2 Constraints

With some combinations of terms and priors, some \\\pmb{\beta}^{(m)}\\
are only weakly identified, and have diffuse prior distributions. Even
when this happens, however, the quantity \\g(\mu_i) = \sum\_{m=0}^M
\beta\_{j_i^m}^{(m)}\\ is still well identified, so the weak
identification may not matter to the aims of the analysis.

If, however, stronger identification is required, it can be achieved by
imposing constraints on the elements of the \\\pmb{\beta}^{(m)}\\. This
is done via the `con` argument. At present only two choices for `con`
have been implemented. The first is `"none"`, where no constraints are
applied. This is the default. The second is `"by"`.

The `"by"` option can only be used if \\\pmb{\beta}^{(m)}\\ has an
‘along’ dimension. If `con` is `"by"`, then within each element \\v\\ of
the ‘along’ dimension, the sum of the \\\beta_j^{(m)}\\ across each ‘by’
dimension is zero. For instance, if \\\pmb{\beta}^{(m)}\\ is an
interaction between time, region, and sex, with time as the ‘along’
variable, then within each combination of time and region, the values
for females and males sum to zero, and within each combination of time
and sex, the values for regions sum to zero.

`"by"` constraints are implemented internally by drawing values within
an unrestricted lower-dimensional space, and then transforming to the
restricted higher-dimensional space. The number of unrestricted
combinations of the ‘by’ variables is \\\begin{equation} L_m = \prod_k
(d_k - 1), \end{equation}\\ where \\d_k\\ is the number of elements in
the \\k\\th ‘by’ variable. For instance, a random walk prior for a
time-region interaction with \\R\\ regions has \\U_m = R\\ and \\L_m =
R - 1\\. It consists of \\L_m\\ unrestricted random walks along time,
which are converted into \\U_m\\ random walks that sum to zero across
region. Matrices for transforming between the unrestricted and
restricted spaces are constructed using the QR decomposition, as
described in Section 1.8.1 of Wood (2017). Dynamic SVD-based priors (eg
Sections [5.20](#sec:pr-svd-rw)) use the same transformation, applied to
the SVD coefficients. A time-region interaction with \\R\\ regions and
\\K_m\\ components consists of \\K_m L_m\\ unrestricted coefficient
series along time, which are converted into age profiles for \\U_m\\
regions that sum to zero across region and across age.

With this transformation, when the term is the sum of two series, such
as a random walk and a seasonal effect, or a random walk and an AR
series, each series sums to zero as well.

#### 5.1.3 t-distributed innovations

Priors built on random walks have an optional argument `df`. The priors
are [`RW()`](https://bayesiandemography.github.io/bage/reference/RW.md),
[`RW2()`](https://bayesiandemography.github.io/bage/reference/RW2.md),
[`DRW()`](https://bayesiandemography.github.io/bage/reference/DRW.md),
[`DRW2()`](https://bayesiandemography.github.io/bage/reference/DRW2.md),
[`RW_Seas()`](https://bayesiandemography.github.io/bage/reference/RW_Seas.md),
[`RW2_Seas()`](https://bayesiandemography.github.io/bage/reference/RW2_Seas.md),
[`RW2_AR()`](https://bayesiandemography.github.io/bage/reference/RW2_AR.md),
[`RW2_AR1()`](https://bayesiandemography.github.io/bage/reference/RW2_AR1.md),
[`RW2_Infant()`](https://bayesiandemography.github.io/bage/reference/RW2_Infant.md),
[`SVD_RW()`](https://bayesiandemography.github.io/bage/reference/SVD_AR.md),
[`SVD_RW2()`](https://bayesiandemography.github.io/bage/reference/SVD_AR.md),
[`SVD_DRW()`](https://bayesiandemography.github.io/bage/reference/SVD_AR.md),
and
[`SVD_DRW2()`](https://bayesiandemography.github.io/bage/reference/SVD_AR.md).
By default, innovations in the random walk are normally distributed.
When `df` is supplied, each term of the form \\\text{N}(\mu, \tau_m^2)\\
in the model for innovations becomes \\\text{t}\_{\nu_m}(\mu,
\tau_m^2)\\, a t distribution with \\\nu_m\\ degrees of freedom,
location \\\mu\\, and scale \\\tau_m\\, with density \\\begin{equation}
p(x) = \frac{\Gamma\left(\frac{\nu_m +
1}{2}\right)}{\Gamma\left(\frac{\nu_m}{2}\right) \sqrt{\nu_m \pi} \\
\tau_m} \left(1 + \frac{(x - \mu)^2}{\nu_m \tau_m^2}\right)^{-(\nu_m +
1)/2}. \end{equation}\\ Nothing else in the model changes. In
particular, initial values, the seasonal effects in
[`RW_Seas()`](https://bayesiandemography.github.io/bage/reference/RW_Seas.md)
and
[`RW2_Seas()`](https://bayesiandemography.github.io/bage/reference/RW2_Seas.md),
and the AR components in
[`RW2_AR()`](https://bayesiandemography.github.io/bage/reference/RW2_AR.md)
and
[`RW2_AR1()`](https://bayesiandemography.github.io/bage/reference/RW2_AR1.md)
keep their normal distributions, and \\\tau_m\\ keeps its half-normal
prior.

With \\\nu_m = 1\\, the t distribution is a Cauchy distribution. As
\\\nu_m\\ increases, the t distribution approaches the normal, and
`df = Inf` gives the same model as the default. Smaller values of
\\\nu_m\\ allow occasional large jumps, such as those caused by wars,
pandemics, or changes in definitions, while leaving typical steps
similar in size to steps under normal innovations. Values between 3 and
7 suit series with occasional jumps. Setting `df` to 2 or less can make
fitting fail.

When `df` is supplied, \\\tau_m\\ is a scale parameter, rather than a
standard deviation, and is labelled `"scale"` rather than `"sd"` in the
output of
[`components()`](https://generics.r-lib.org/reference/components.html)
(`"scale_rw"` rather than `"sd_rw"` in
[`RW2_AR()`](https://bayesiandemography.github.io/bage/reference/RW2_AR.md)
and
[`RW2_AR1()`](https://bayesiandemography.github.io/bage/reference/RW2_AR1.md)).
When \\\nu_m \> 2\\, the standard deviation of the innovations is
\\\begin{equation} \tau_m \sqrt{\frac{\nu_m}{\nu_m - 2}}.
\end{equation}\\ When \\\nu_m \le 2\\, the variance of the innovations
is infinite.

Forecasts use the same t distribution for innovations, so they are draws
from the fitted model, and include occasional large jumps. The jumps
mainly affect the outer quantiles of the forecasts. When \\\nu_m \le
1\\, the forecast mean does not exist, though quantiles, such as medians
and the limits of credible intervals, do.

#### 5.1.4 Algorithm for assigning default priors

- If \\\pmb{\beta}^{(m)}\\ has one or two elements, assign
  \\\pmb{\beta}^{(m)}\\ a fixed-normal prior (Section
  [5.3](#sec:pr-fnorm));
- otherwise, if \\\pmb{\beta}^{(m)}\\ involves time, assign
  \\\pmb{\beta}^{(m)}\\ a random walk prior (Section [5.4](#sec:pr-rw))
  along the time dimension;
- otherwise, if \\\pmb{\beta}^{(m)}\\ involves age, assign
  \\\pmb{\beta}^{(m)}\\ a random walk prior (Section [5.4](#sec:pr-rw))
  along the age dimension;
- otherwise, assign \\\pmb{\beta}^{(m)}\\ a normal prior (Section
  [5.2](#sec:pr-norm))

The intercept term \\\pmb{\beta}^{(0)}\\ can only be given a
fixed-normal prior (Section [5.3](#sec:pr-fnorm)) or a Known prior
(Section [5.22](#sec:pr-known)).

### 5.2 N()

#### 5.2.1 Model

Exchangeable normal

\\\begin{align} \beta_j^{(m)} & \sim \text{N}\left(0, \tau_m^2 \right)
\\ \tau_m & \sim \text{N}^+\left(0, (A\_{\tau}^{(m)})^2\right)
\end{align}\\

#### 5.2.2 Forecasting

\\\begin{equation} \beta\_{J_m+h}^{(m)} \sim \text{N}(0, \tau_m^2)
\end{equation}\\

where \\h = 1, \cdots, H\\.

#### 5.2.3 Code

    N(s = 1)

- `s` is \\A\_{\tau}^{(m)}\\. Defaults to 1.

### 5.3 NFix()

#### 5.3.1 Model

Exchangeable normal, with fixed standard deviation

\\\begin{equation} \beta_j^{(m)} \sim \text{N}\left(0,
(A_0^{(m)})^2\right) \end{equation}\\

#### 5.3.2 Forecasting

\\\begin{equation} \beta\_{J_m+h}^{(m)} \sim \text{N}(0, (A_0^{(m)})^2)
\end{equation}\\

where \\h = 1, \cdots, H\\.

#### 5.3.3 Code

    NFix(sd = 1)

- `sd` is \\A_0^{(m)}\\. Defaults to 1.

### 5.4 RW()

#### 5.4.1 Model

Random walk

\\\begin{align} \beta\_{u,1}^{(m)} & \sim \text{N}\left(0,
(A_0^{(m)})^2\right) \\ \beta\_{u,v}^{(m)} & \sim
\text{N}(\beta\_{u,v-1}^{(m)}, \tau_m^2), \quad v = 2, \cdots, V_m \\
\tau_m & \sim \text{N}^+\left(0, (A\_{\tau}^{(m)})^2\right)
\end{align}\\

where \\V_m \ge 2\\.

\\A_0^{(m)}\\ can be 0, implying that \\\beta\_{u,1}^{(m)}\\ is fixed at
0.

If `df` is supplied, the normal distributions for
\\\beta\_{u,v}^{(m)}\\, \\v \ge 2\\, are replaced by t distributions
with \\\nu_m\\ degrees of freedom, in the model and in forecasts
(Section [5.1.3](#sec:t-innov)).

When \\U_m \> 1\\, constraints (Section [5.1.2](#sec:constraints)) can
be applied.

#### 5.4.2 Forecasting

\\\begin{equation} \beta\_{u,V_m+h}^{(m)} \sim
\text{N}(\beta\_{u,V_m+h-1}^{(m)}, \tau_m^2) \end{equation}\\

where \\h = 1, \cdots, H\\.

If the prior includes sum-to-zero constraints, means are subtracted from
the forecasted values within each combination of ‘along’ and ‘by’
variables.

#### 5.4.3 Code

    RW(s = 1,
       sd = 1,
       along = NULL,
       con = c("none", "by"),
       df = NULL)

- `s` is \\A\_{\tau}^{(m)}\\. Defaults to 1.
- `sd` is \\A_0^{(m)}\\. Defaults to 1.
- `along` used to identify ‘along’ and ‘by’ dimensions.
- if `con` is `"by"`, sum-to-zero constraints are applied.
- `df` is \\\nu_m\\. The default, `NULL`, gives normal innovations
  (Section [5.1.3](#sec:t-innov)).

### 5.5 RW2()

#### 5.5.1 Model

Second-order random walk

\\\begin{align} \beta\_{u,1}^{(m)} & \sim \text{N}\left(0,
(A_0^{(m)})^2\right) \\ \beta\_{u,2}^{(m)} & \sim
\text{N}\left(\beta\_{u,1}^{(m)}, (A\_{\eta}^{(m)})^2\right) \\
\beta\_{u,v}^{(m)} & \sim \text{N}\left(2 \beta\_{u,v-1}^{(m)} -
\beta\_{u,v-2}^{(m)}, \tau_m^2\right), \quad v = 3, \cdots, V_m \\
\tau_m & \sim \text{N}^+\left(0, (A\_{\tau}^{(m)})^2\right)
\end{align}\\

where \\V_m \ge 3\\.

\\A_0^{(m)}\\ can be 0, implying that \\\beta\_{u,1}^{(m)}\\ is fixed at
0.

\\A\_{\eta}^{(m)}\\ cannot be 0.

If `df` is supplied, the normal distributions for
\\\beta\_{u,v}^{(m)}\\, \\v \ge 3\\, are replaced by t distributions
with \\\nu_m\\ degrees of freedom, in the model and in forecasts
(Section [5.1.3](#sec:t-innov)).

When \\U_m \> 1\\, constraints (Section [5.1.2](#sec:constraints)) can
be applied.

#### 5.5.2 Forecasting

\\\begin{equation} \beta\_{u,V_m+h}^{(m)} \sim \text{N}(2
\beta\_{u,V_m+h-1}^{(m)} - \beta\_{u,V_m+h-2}^{(m)}, \tau_m^2)
\end{equation}\\

where \\h = 1, \cdots, H\\.

If the prior includes sum-to-zero constraints, means are subtracted from
the forecasted values within each combination of ‘along’ and ‘by’
variables.

#### 5.5.3 Code

    RW2(s = 1,
        sd = 1,
        sd_slope = 1,
        along = NULL,
        con = c("none", "by"),
        df = NULL)

- `s` is \\A\_{\tau}^{(m)}\\
- `sd` is \\A_0^{(m)}\\
- `sd_slope` is \\A\_{\eta}^{(m)}\\
- `along` used to identify ‘along’ and ‘by’ dimensions
- if `con` is `"by"`, sum-to-zero constraints are applied
- `df` is \\\nu_m\\. The default, `NULL`, gives normal innovations
  (Section [5.1.3](#sec:t-innov)).

### 5.6 DRW()

#### 5.6.1 Model

Damped random walk

\\\begin{align} \beta\_{u,1}^{(m)} & \sim \text{N}\left(0,
(A_0^{(m)})^2\right) \\ \beta\_{u,v}^{(m)} & \sim \text{N}(\phi_m
\beta\_{u,v-1}^{(m)}, \tau_m^2), \quad v = 2, \cdots, V_m \\ \phi_m & =
a\_{0,m} + (a\_{1,m} - a\_{0,m}) \phi_m^{\prime} \\ \phi_m^{\prime} &
\sim \text{Beta}(S_1^{(m)}, S_2^{(m)}) \\ \tau_m & \sim
\text{N}^+\left(0, (A\_{\tau}^{(m)})^2\right) \end{align}\\

where \\V_m \ge 2\\.

\\A_0^{(m)}\\ can be 0, implying that \\\beta\_{u,1}^{(m)}\\ is fixed at
0.

\\A\_{\tau}^{(m)}\\ (`s`), `shape1`, and `shape2` must be positive.

We require that \\-1 \le a\_{0,m} \< a\_{1,m} \le 1\\. The coefficient
\\\phi_m\\ lies strictly between these bounds.

If `df` is supplied, the normal distributions for
\\\beta\_{u,v}^{(m)}\\, \\v \ge 2\\, are replaced by t distributions
with \\\nu_m\\ degrees of freedom, in the model and in forecasts
(Section [5.1.3](#sec:t-innov)).

When \\U_m \> 1\\, constraints (Section [5.1.2](#sec:constraints)) can
be applied.

#### 5.6.2 Forecasting

\\\begin{equation} \beta\_{u,V_m+h}^{(m)} \sim \text{N}(\phi_m
\beta\_{u,V_m+h-1}^{(m)}, \tau_m^2) \end{equation}\\

where \\h = 1, \cdots, H\\.

If the prior includes sum-to-zero constraints, means are subtracted from
the forecasted values within each combination of ‘along’ and ‘by’
variables.

#### 5.6.3 Code

    DRW(s = 1,
        sd = 1,
        shape1 = 5,
        shape2 = 5,
        min = 0.8,
        max = 0.98,
        along = NULL,
        con = c("none", "by"),
        df = NULL)

- `s` is \\A\_{\tau}^{(m)}\\. Defaults to 1.
- `sd` is \\A_0^{(m)}\\. Defaults to 1.
- `shape1` is \\S_1^{(m)}\\
- `shape2` is \\S_2^{(m)}\\
- `min` is \\a\_{0,m}\\
- `max` is \\a\_{1,m}\\
- `along` used to identify ‘along’ and ‘by’ dimensions.
- if `con` is `"by"`, sum-to-zero constraints are applied.
- `df` is \\\nu_m\\. The default, `NULL`, gives normal innovations
  (Section [5.1.3](#sec:t-innov)).

### 5.7 DRW2()

#### 5.7.1 Model

Damped second-order random walk

\\\begin{align} \beta\_{u,1}^{(m)} & \sim \text{N}\left(0,
(A_0^{(m)})^2\right) \\ \beta\_{u,2}^{(m)} & \sim
\text{N}\left(\beta\_{u,1}^{(m)}, (A\_{\eta}^{(m)})^2\right) \\
\beta\_{u,v}^{(m)} & \sim \text{N}\left(\beta\_{u,v-1}^{(m)} + \phi_m
(\beta\_{u,v-1}^{(m)} - \beta\_{u,v-2}^{(m)}), \tau_m^2\right), \quad v
= 3, \cdots, V_m \\ \phi_m & = a\_{0,m} + (a\_{1,m} - a\_{0,m})
\phi_m^{\prime} \\ \phi_m^{\prime} & \sim \text{Beta}(S_1^{(m)},
S_2^{(m)}) \\ \tau_m & \sim \text{N}^+\left(0,
(A\_{\tau}^{(m)})^2\right) \end{align}\\

where \\V_m \ge 3\\.

\\A_0^{(m)}\\ can be 0, implying that \\\beta\_{u,1}^{(m)}\\ is fixed at
0.

\\A\_{\eta}^{(m)}\\, \\A\_{\tau}^{(m)}\\ (`s`), `shape1`, and `shape2`
must be positive.

We require that \\-1 \le a\_{0,m} \< a\_{1,m} \le 1\\. The coefficient
\\\phi_m\\ lies strictly between these bounds.

If `df` is supplied, the normal distributions for
\\\beta\_{u,v}^{(m)}\\, \\v \ge 3\\, are replaced by t distributions
with \\\nu_m\\ degrees of freedom, in the model and in forecasts
(Section [5.1.3](#sec:t-innov)).

When \\U_m \> 1\\, constraints (Section [5.1.2](#sec:constraints)) can
be applied.

#### 5.7.2 Forecasting

\\\begin{equation} \beta\_{u,V_m+h}^{(m)} \sim \text{N}(
\beta\_{u,V_m+h-1}^{(m)} + \phi_m (\beta\_{u,V_m+h-1}^{(m)} -
\beta\_{u,V_m+h-2}^{(m)}), \tau_m^2) \end{equation}\\

where \\h = 1, \cdots, H\\.

If the prior includes sum-to-zero constraints, means are subtracted from
the forecasted values within each combination of ‘along’ and ‘by’
variables.

#### 5.7.3 Code

    DRW2(s = 1,
         sd = 1,
         sd_slope = 1,
         shape1 = 5,
         shape2 = 5,
         min = 0.8,
         max = 0.98,
         along = NULL,
         con = c("none", "by"),
         df = NULL)

- `s` is \\A\_{\tau}^{(m)}\\
- `sd` is \\A_0^{(m)}\\
- `sd_slope` is \\A\_{\eta}^{(m)}\\
- `shape1` is \\S_1^{(m)}\\
- `shape2` is \\S_2^{(m)}\\
- `min` is \\a\_{0,m}\\
- `max` is \\a\_{1,m}\\
- `along` used to identify ‘along’ and ‘by’ dimensions
- if `con` is `"by"`, sum-to-zero constraints are applied
- `df` is \\\nu_m\\. The default, `NULL`, gives normal innovations
  (Section [5.1.3](#sec:t-innov)).

### 5.8 AR()

#### 5.8.1 Model

\\\begin{equation} \beta\_{u,v}^{(m)} \sim \text{N}\left(\phi_1^{(m)}
\beta\_{u,v-1}^{(m)} + \cdots + \phi\_{K_m}^{(m)}
\beta\_{u,v-{K_m}}^{(m)}, \omega_m^2\right), \quad v = K_m + 1, \cdots,
V_m. \end{equation}\\

where \\V_m \ge K_m + 1\\.

Internally, TMB uses the Durbin-Levinson recursion, under the assumption
of stationarity, to derive values for \\\beta\_{u,v}^{(m)}\\, \\v = 1,
\cdots, K_m\\, and for \\\omega_m\\. This gives every term
\\\beta\_{u,v}^{(m)}\\ the same marginal variance. We denote this
marginal variance \\\tau_m^2\\, and assign it a prior \\\begin{equation}
\tau_m \sim \text{N}^+(0, (A\_{\tau}^{(m)})^2). \end{equation}\\ The
coefficients \\\phi_1^{(m)}, \cdots, \phi\_{K_m}^{(m)}\\ are derived
from partial autocorrelations \\r_1^{(m)}, \cdots, r\_{K_m}^{(m)}\\,
using the Durbin-Levinson recursion \\\begin{align} \phi_1^{(m,1)} & =
r_1^{(m)} \\ \phi_j^{(m,k)} & = \phi_j^{(m,k-1)} - r_k^{(m)}
\phi\_{k-j}^{(m,k-1)}, \quad j = 1, \cdots, k - 1 \\ \phi_k^{(m,k)} & =
r_k^{(m)} \end{align}\\ for \\k = 2, \cdots, K_m\\, with \\\phi_k^{(m)}
= \phi_k^{(m,K_m)}\\. Partial autocorrelation \\r_k^{(m)}\\ is the
correlation between terms \\k\\ steps apart, after removing the effect
of the terms in between. Any set of values for the \\r_k^{(m)}\\ lying
in \\(-1, 1)\\ implies a stationary process, and every stationary
process has exactly one such set (Barndorff-Nielsen and Schou 1973;
Monahan 1984). The innovation variance is \\\begin{equation} \omega_m^2
= \tau_m^2 \prod\_{k=1}^{K_m} \left(1 - (r_k^{(m)})^2\right).
\end{equation}\\ Each of the \\r_k^{(m)}\\ has prior \\\begin{equation}
\frac{r_k^{(m)} + 1}{2} \sim \text{Beta}(S_1^{(m)}, S_2^{(m)}).
\end{equation}\\

\\A\_{\tau}^{(m)}\\ (`s`), `shape1`, and `shape2` must be positive.

When \\K_m = 1\\, \\\phi_1^{(m)} = r_1^{(m)}\\.

#### 5.8.2 Forecasting

\\\begin{equation} \beta\_{u,V_m + h}^{(m)} \sim
\text{N}\left(\phi_1^{(m)} \beta\_{u,V_m + h - 1}^{(m)} + \cdots +
\phi\_{K_m}^{(m)} \beta\_{u,V_m+h-K_m}^{(m)}, \omega_m^2\right)
\end{equation}\\

where \\h = 1, \cdots, H\\.

#### 5.8.3 Code

    AR(n_coef = 2,
       s = 1,
       shape1 = 5,
       shape2 = 5,
       along = NULL,
       con = c("none", "by"))

- `n_coef` is \\K_m\\
- `s` is \\A\_{\tau}^{(m)}\\
- `shape1` is \\S_1^{(m)}\\
- `shape2` is \\S_2^{(m)}\\
- `along` is used to identify the ‘along’ and ‘by’ dimensions
- if `con` is `"by"`, sum-to-zero constraints are applied

### 5.9 AR1()

Special case of
[`AR()`](https://bayesiandemography.github.io/bage/reference/AR.md),
with extra options for autocorrelation coefficient.

#### 5.9.1 Model

\\\begin{align} \beta\_{u,1}^{(m)} & \sim \text{N}(0, \tau_m^2) \\
\beta\_{u,v}^{(m)} & \sim \text{N}(\phi_m \beta\_{u,v-1}^{(m)}, (1 -
\phi_m^2) \tau_m^2) \quad v = 2, \cdots, V_m \\ \phi_m & = a\_{0,m} +
(a\_{1,m} - a\_{0,m}) \phi_m^{\prime} \\ \phi_m^{\prime} & \sim
\text{Beta}(S_1^{(m)}, S_2^{(m)}) \\ \tau_m & \sim \text{N}^+\left(0,
(A\_{\tau}^{(m)})^2\right). \end{align}\\ This is adapted from the
specification used for AR1 densities in
[TMB](http://kaskr.github.io/adcomp/classdensity_1_1AR1__t.md). It
implies that the marginal variance of all \\\beta\_{u,v}^{(m)}\\ is
\\\tau_m^2\\. We require that \\-1 \le a\_{0,m} \< a\_{1,m} \le 1\\. The
coefficient \\\phi_m\\ lies strictly between these bounds.

#### 5.9.2 Forecasting

\\\begin{equation} \beta\_{u,V_m + h}^{(m)} \sim \text{N}\left(\phi_m
\beta\_{u,V_m + h - 1}^{(m)}, (1 - \phi_m^2) \tau_m^2\right)
\end{equation}\\

where \\h = 1, \cdots, H\\.

#### 5.9.3 Code

    AR1(s = 1,
        shape1 = 5,
        shape2 = 5,
        min = 0.8,
        max = 0.98,
        along = NULL,
        con = c("none", "by"))

- `s` is \\A\_{\tau}^{(m)}\\
- `shape1` is \\S_1^{(m)}\\
- `shape2` is \\S_2^{(m)}\\
- `min` is \\a\_{0,m}\\
- `max` is \\a\_{1,m}\\
- `along` is used to identify ‘along’ and ‘by’ dimensions

The defaults for `min` and `max` are based on the defaults for function
`ets()` in R package **forecast** (Hyndman and Khandakar 2008).

### 5.10 Lin()

#### 5.10.1 Model

\\\begin{align} \beta\_{u,v}^{(m)} & = \alpha\_{u,v}^{(m)} +
\epsilon\_{u,v}^{(m)} \\ \alpha\_{u,v}^{(m)} & = \left(v - \frac{V_m +
1}{2}\right) \eta_u^{(m)} \\ \eta_u^{(m)} & \sim
\text{N}\left(B\_{\eta}^{(m)}, (A\_{\eta}^{(m)})^2\right)\\
\epsilon\_{u,v}^{(m)} & \sim \text{N}(0, \tau_m^2) \\ \tau_m & \sim
\text{N}^+\left(0, (A\_{\tau}^{(m)})^2\right) \end{align}\\

where \\V_m \ge 2\\.

Note that \\\sum\_{v=1}^{V_m} \alpha\_{u,v}^{(m)} = 0\\.

\\A\_{\eta}^{(m)}\\ (`sd_slope`) must be positive.

Scale parameter \\A\_{\tau}^{(m)}\\ is allowed to equal 0, in which case
the model reduces to \\\begin{align} \beta\_{u,v}^{(m)} & = \left(v -
\frac{V_m + 1}{2}\right) \eta_u^{(m)} \\ \eta_u^{(m)} & \sim
\text{N}\left(B\_{\eta}^{(m)}, (A\_{\eta}^{(m)})^2\right) \end{align}\\

#### 5.10.2 Forecasting

\\\begin{equation} \beta\_{u,V_m + h}^{(m)} \sim
\text{N}\left(\left(\frac{V_m - 1}{2}+ h\right) \eta_u^{(m)},
\tau_m^2\right) \end{equation}\\

When \\A\_{\tau}^{(m)} = 0\\, this reduces to \\\begin{equation}
\beta\_{u,V_m + h}^{(m)} = \left(\frac{V_m - 1}{2}+ h\right)
\eta_u^{(m)} \end{equation}\\

where \\h = 1, \cdots, H\\.

#### 5.10.3 Code

    Lin(s = 1,
        mean_slope = 0,
        sd_slope = 1,
        along = NULL,
        con = c("none", "by"))

- `s` is \\A\_{\tau}^{(m)}\\
- `mean_slope` is \\B\_{\eta}^{(m)}\\
- `sd_slope` is \\A\_{\eta}^{(m)}\\
- `along` is used to identify ‘along’ and ‘by’ dimensions
- if `con` is `"by"`, sum-to-zero constraints are applied

### 5.11 RW2_Infant()

#### 5.11.1 Model

Second-order random walk with infant indicator. Designed for age
profiles for mortality rates. Along dimension must be age.

\\\begin{align} \beta\_{u,1}^{(m)} & \sim \text{N}(0, 1) \\
\beta\_{u,2}^{(m)} & \sim \text{N}\left(0, (A\_{\eta}^{(m)})^2\right) \\
\beta\_{u,3}^{(m)} & \sim \text{N}\left(2 \beta\_{u,2}^{(m)},
\tau_m^2\right) \\ \beta\_{u,v}^{(m)} & \sim \text{N}\left(2
\beta\_{u,v-1}^{(m)} - \beta\_{u,v-2}^{(m)}, \tau_m^2\right), \quad v =
4, \cdots, V_m \\ \tau_m & \sim \text{N}^+\left(0,
(A\_{\tau}^{(m)})^2\right) \end{align}\\

where \\V_m \ge 3\\.

\\A\_{\tau}^{(m)}\\ (`s`) and \\A\_{\eta}^{(m)}\\ (`sd_slope`) must be
positive.

When \\U_m \> 1\\, constraints (Section [5.1.2](#sec:constraints)) can
be applied.

#### 5.11.2 Forecasting

Terms with an
[`RW2_Infant()`](https://bayesiandemography.github.io/bage/reference/RW2_Infant.md)
prior cannot be forecasted.

#### 5.11.3 Code

    RW2_Infant(s = 1,
               sd_slope = 1,
               con = c("none", "by"),
               df = NULL)

- `s` is \\A\_{\tau}^{(m)}\\
- `sd_slope` is \\A\_{\eta}^{(m)}\\
- if `con` is `"by"`, sum-to-zero constraints are applied
- `df` is \\\nu_m\\. The default, `NULL`, gives normal innovations
  (Section [5.1.3](#sec:t-innov)).

### 5.12 RW2_AR()

#### 5.12.1 Model

\\\begin{align} \beta\_{u,v}^{(m)} & = \alpha\_{u,v}^{(m)} +
\epsilon\_{u,v}^{(m)} \\ \alpha\_{u,1}^{(m)} & \sim \text{N}\left(0,
(A_0^{(m)})^2\right) \\ \alpha\_{u,2}^{(m)} & \sim
\text{N}\left(\alpha\_{u,1}^{(m)}, (A\_{\eta}^{(m)})^2\right) \\
\alpha\_{u,v}^{(m)} & \sim \text{N}\left(2 \alpha\_{u,v-1}^{(m)} -
\alpha\_{u,v-2}^{(m)}, \tau_m^2\right), \quad v = 3, \cdots, V_m \\
\tau_m & \sim \text{N}^+\left(0, (A\_{\tau}^{(m)})^2\right) \\
\epsilon\_{u,v}^{(m)} & \sim \text{N}\left(\phi_1^{(m)}
\epsilon\_{u,v-1}^{(m)} + \cdots + \phi\_{K_m}^{(m)}
\epsilon\_{u,v-{K_m}}^{(m)}, \omega_m^2\right), \quad v = K_m + 1,
\cdots, V_m \end{align}\\

where \\V_m \ge \max(3, K_m + 1)\\.

\\A_0^{(m)}\\ can be 0, implying that \\\alpha\_{u,1}^{(m)}\\ is fixed
at 0.

Internally, TMB uses the Durbin-Levinson recursion, under the assumption
of stationarity, to derive values for \\\epsilon\_{u,v}^{(m)}\\, \\v =
1, \cdots, K_m\\, and for \\\omega_m\\. This gives every term
\\\epsilon\_{u,v}^{(m)}\\ the same marginal variance. We denote this
marginal variance \\\tilde{\tau}\_m^2\\, and assign it a prior
\\\begin{equation} \tilde{\tau}\_m \sim \text{N}^+(0,
(A\_{\tilde{\tau}}^{(m)})^2). \end{equation}\\ The coefficients
\\\phi_1^{(m)}, \cdots, \phi\_{K_m}^{(m)}\\ are derived from partial
autocorrelations \\r_1^{(m)}, \cdots, r\_{K_m}^{(m)}\\, as described in
Section [5.8](#sec:pr-ar), which guarantees stationarity. Each of the
\\r_k^{(m)}\\ has prior \\\begin{equation} \frac{r_k^{(m)} + 1}{2} \sim
\text{Beta}(S_1^{(m)}, S_2^{(m)}). \end{equation}\\

\\A\_{\tau}^{(m)}\\ (`s_rw`), \\A\_{\tilde{\tau}}^{(m)}\\ (`s_ar`),
\\A\_{\eta}^{(m)}\\ (`sd_slope`), `shape1`, `shape2`, and `df` (if
supplied) must all be positive.

If `df` is supplied, the normal distributions for
\\\alpha\_{u,v}^{(m)}\\, \\v \ge 3\\, are replaced by t distributions
with \\\nu_m\\ degrees of freedom, in the model and in forecasts
(Section [5.1.3](#sec:t-innov)). The AR errors stay normal.

When \\U_m \> 1\\, constraints (Section [5.1.2](#sec:constraints)) can
be applied.

#### 5.12.2 Forecasting

\\\begin{align} \beta\_{u,V_m+h}^{(m)} & = \alpha\_{u,V_m+h}^{(m)} +
\epsilon\_{u,V_m+h}^{(m)} \\ \alpha\_{u,V_m+h}^{(m)} \sim \text{N}(2
\alpha\_{u,V_m+h-1}^{(m)} - \alpha\_{u,V_m+h-2}^{(m)}, \tau_m^2) \\
\epsilon\_{u,V_m+h}^{(m)} & \sim \text{N}\left(\phi_1^{(m)}
\epsilon\_{u,V_m + h - 1}^{(m)} + \cdots + \phi\_{K_m}^{(m)}
\epsilon\_{u,V_m+h-K_m}^{(m)}, \omega_m^2\right) \end{align}\\

where \\h = 1, \cdots, H\\.

#### 5.12.3 Code

    RW2_AR(s_rw = 1,
           sd = 1,
           sd_slope = 1,
           n_coef = 2,
           s_ar = 1,
           shape1 = 5,
           shape2 = 5,
           along = NULL,
           con = c("none", "by"),
           df = NULL)

- `s_rw` is \\A\_{\tau}^{(m)}\\
- `sd` is \\A_0^{(m)}\\
- `sd_slope` is \\A\_{\eta}^{(m)}\\
- `n_coef` is \\K_m\\
- `s_ar` is \\A\_{\tilde{\tau}}^{(m)}\\
- `shape1` is \\S_1^{(m)}\\
- `shape2` is \\S_2^{(m)}\\
- `along` is used to identify ‘along’ and ‘by’ variables
- if `con` is `"by"`, sum-to-zero constraints are applied
- `df` is \\\nu_m\\. The default, `NULL`, gives normal innovations for
  the random walk. If `df` is supplied, it affects only that walk, and
  the AR errors stay normal (Section [5.1.3](#sec:t-innov)).

### 5.13 RW2_AR1()

Special case of
[`RW2_AR()`](https://bayesiandemography.github.io/bage/reference/RW2_AR.md),
with extra options for autocorrelation coefficient.

#### 5.13.1 Model

\\\begin{align} \beta\_{u,v}^{(m)} & = \alpha\_{u,v}^{(m)} +
\epsilon\_{u,v}^{(m)} \\ \alpha\_{u,1}^{(m)} & \sim \text{N}\left(0,
(A_0^{(m)})^2\right) \\ \alpha\_{u,2}^{(m)} & \sim
\text{N}\left(\alpha\_{u,1}^{(m)}, (A\_{\eta}^{(m)})^2\right) \\
\alpha\_{u,v}^{(m)} & \sim \text{N}\left(2 \alpha\_{u,v-1}^{(m)} -
\alpha\_{u,v-2}^{(m)}, \tau_m^2\right), \quad v = 3, \cdots, V_m \\
\tau_m & \sim \text{N}^+\left(0, (A\_{\tau}^{(m)})^2\right) \\
\epsilon\_{u,1}^{(m)} & \sim \text{N}\left(0, \tilde{\tau}\_m^2 \right)
\\ \epsilon\_{u,v}^{(m)} & \sim \text{N}\left(\phi_m
\epsilon\_{u,v-1}^{(m)}, (1 - \phi_m^2) \tilde{\tau}\_m^2 \right), \quad
v = 2, \cdots, V_m \\ \phi_m & = a\_{0,m} + (a\_{1,m} - a\_{0,m})
\phi_m^{\prime} \\ \phi_m^{\prime} & \sim \text{Beta}(S_1^{(m)},
S_2^{(m)}) \\ \tilde{\tau}\_m & \sim \text{N}^+\left(0,
(A\_{\tilde{\tau}}^{(m)})^2\right). \end{align}\\

where \\V_m \ge 3\\.

\\A_0^{(m)}\\ can be 0, implying that \\\alpha\_{u,1}^{(m)}\\ is fixed
at 0.

\\A\_{\tau}^{(m)}\\ (`s_rw`), \\A\_{\eta}^{(m)}\\ (`sd_slope`),
\\A\_{\tilde{\tau}}^{(m)}\\ (`s_ar`), `shape1`, `shape2`, and `df` (if
supplied) must all be positive.

We require that \\-1 \le a\_{0,m} \< a\_{1,m} \le 1\\. The coefficient
\\\phi_m\\ lies strictly between these bounds.

When \\U_m \> 1\\, constraints (Section [5.1.2](#sec:constraints)) can
be applied.

#### 5.13.2 Forecasting

\\\begin{align} \beta\_{u,V_m+h}^{(m)} & = \alpha\_{u,V_m+h}^{(m)} +
\epsilon\_{u,V_m+h}^{(m)} \\ \alpha\_{u,V_m+h}^{(m)} & \sim \text{N}(2
\alpha\_{u,V_m+h-1}^{(m)} - \alpha\_{u,V_m+h-2}^{(m)}, \tau_m^2) \\
\epsilon\_{u,V_m+h}^{(m)} & \sim \text{N}\left(\phi_m
\epsilon\_{u,V_m+h-1}^{(m)}, (1 - \phi_m^2) \tilde{\tau}\_m^2\right)
\end{align}\\

where \\h = 1, \cdots, H\\.

#### 5.13.3 Code

    RW2_AR1(s_rw = 1,
            sd = 1,
            sd_slope = 1,
            s_ar = 1,
            shape1 = 5,
            shape2 = 5,
            min = 0.8,
            max = 0.98,
            along = NULL,
            con = c("none", "by"),
            df = NULL)

- `s_rw` is \\A\_{\tau}^{(m)}\\
- `sd` is \\A_0^{(m)}\\
- `sd_slope` is \\A\_{\eta}^{(m)}\\
- `s_ar` is \\A\_{\tilde{\tau}}^{(m)}\\
- `shape1` is \\S_1^{(m)}\\
- `shape2` is \\S_2^{(m)}\\
- `min` is \\a\_{0,m}\\
- `max` is \\a\_{1,m}\\
- `along` is used to identify ‘along’ and ‘by’ variables
- if `con` is `"by"`, sum-to-zero constraints are applied
- `df` is \\\nu_m\\. The default, `NULL`, gives normal innovations. A
  non-`NULL` value gives the random walk innovations a t distribution
  (Section [5.1.3](#sec:t-innov)).

### 5.14 RW_Seas()

#### 5.14.1 Model

Random walk with seasonal effect

\\\begin{align} \beta\_{u,v}^{(m)} & = \alpha\_{u,v}^{(m)} +
\lambda\_{u,v}^{(m)}, \quad v = 1, \cdots, V_m \\ \alpha\_{u,1}^{(m)} &
\sim \text{N}\left(0, (A_0^{(m)})^2 \right) \\ \alpha\_{u,v}^{(m)} &
\sim \text{N}(\alpha\_{u,v-1}^{(m)}, \tau_m^2), \quad v = 2, \cdots, V_m
\\ \lambda\_{u,v}^{(m)} & \sim \text{N}\left(0,
(A\_{\lambda}^{(m)})^2\right), \quad v = 1, \cdots, S_m - 1 \\
\lambda\_{u,v}^{(m)} & = -\sum\_{s=1}^{S_m-1} \lambda\_{u,v-s}^{(m)},
\quad v = S_m,\\ 2S_m, \cdots \\ \lambda\_{u,v}^{(m)} & \sim
\text{N}(\lambda\_{u,v-S_m}^{(m)}, \omega_m^2), \quad \text{otherwise}
\\ \tau_m & \sim \text{N}^+\left(0, (A\_{\tau}^{(m)})^2\right) \\
\omega_m & \sim \text{N}^+\left(0, (A\_{\omega}^{(m)})^2\right)
\end{align}\\

where \\V_m \ge \max(S_m, 2)\\.

\\A_0^{(m)}\\ can be 0, implying that \\\alpha\_{u,1}^{(m)}\\ is fixed
at 0.

\\(A\_{\omega}^{(m)})^2\\ can be set to zero, implying that seasonal
effects are fixed over time.

\\A\_{\tau}^{(m)}\\ (`s`), \\A\_{\lambda}^{(m)}\\ (`sd_seas`), and `df`
(if supplied) must all be positive.

When \\U_m \> 1\\, constraints (Section [5.1.2](#sec:constraints)) can
be applied.

#### 5.14.2 Forecasting

\\\begin{align} \alpha\_{u,V_m+h}^{(m)} & \sim
\text{N}(\alpha\_{u,V_m+h-1}^{(m)}, \tau_m^2) \\
\lambda\_{u,V_m+h}^{(m)} & = -\sum\_{s=1}^{S_m-1}
\lambda\_{u,V_m+h-s}^{(m)}, \quad V_m + h = S_m,\\ 2S_m, \cdots \\
\lambda\_{u,V_m+h}^{(m)} & \sim \text{N}(\lambda\_{u,V_m+h-S_m}^{(m)},
\omega_m^2), \quad \text{otherwise} \\ \beta\_{u,V_m+h}^{(m)} & =
\alpha\_{u,V_m+h}^{(m)} + \lambda\_{u,V_m+h}^{(m)} \end{align}\\

where \\h = 1, \cdots, H\\.

#### 5.14.3 Code

    RW_Seas(n_seas,
            s_seas,
            s = 1,
            sd = 1,
            sd_seas = 1,
            along = NULL,
            con = c("none", "by"),
            df = NULL)

- `n_seas` is \\S_m\\
- `s` is \\A\_{\tau}^{(m)}\\
- `sd` is \\A_0^{(m)}\\
- `s_seas` is \\A\_{\omega}^{(m)}\\
- `sd_seas` is \\A\_{\lambda}^{(m)}\\
- `along` used to identify ‘along’ and ‘by’ dimensions
- if `con` is `"by"`, sum-to-zero constraints are applied
- `df` is \\\nu_m\\. The default, `NULL`, gives normal innovations. A
  non-`NULL` value gives t-distributed innovations to the random walk
  component (Section [5.1.3](#sec:t-innov)).

### 5.15 RW2_Seas()

#### 5.15.1 Model

Second-order random walk, with seasonal effect

\\\begin{align} \beta\_{u,v}^{(m)} & = \alpha\_{u,v}^{(m)} +
\lambda\_{u,v}^{(m)}, \quad v = 1, \cdots, V_m \\ \alpha\_{u,1}^{(m)} &
\sim \text{N}\left(0, (A_0^{(m)})^2 \right) \\ \alpha\_{u,2}^{(m)} &
\sim \text{N}\left(\alpha\_{u,1}^{(m)}, (A\_{\eta}^{(m)})^2\right) \\
\alpha\_{u,v}^{(m)} & \sim \text{N}(2 \alpha\_{u,v-1}^{(m)} -
\alpha\_{u,v-2}^{(m)}, \tau_m^2), \quad v = 3, \cdots, V_m \\
\lambda\_{u,v}^{(m)} & \sim \text{N}\left(0,
(A\_{\lambda}^{(m)})^2\right), \quad v = 1, \cdots, S_m - 1 \\
\lambda\_{u,v}^{(m)} & = -\sum\_{s=1}^{S_m-1} \lambda\_{u,v-s}^{(m)},
\quad v = S_m,\\ 2S_m, \cdots \\ \lambda\_{u,v}^{(m)} & \sim
\text{N}(\lambda\_{u,v-S_m}^{(m)}, \omega_m^2), \quad \text{otherwise}
\\ \tau_m & \sim \text{N}^+\left(0, (A\_{\tau}^{(m)})^2\right) \\
\omega_m & \sim \text{N}^+\left(0, (A\_{\omega}^{(m)})^2\right)
\end{align}\\

where \\V_m \ge \max(S_m, 3)\\.

\\A_0^{(m)}\\ can be 0, implying that \\\alpha\_{u,1}^{(m)}\\ is fixed
at 0.

\\A\_{\omega}^{(m)}\\ can be set to zero, implying that seasonal effects
are fixed over time.

\\A\_{\tau}^{(m)}\\ (`s`), \\A\_{\eta}^{(m)}\\ (`sd_slope`),
\\A\_{\lambda}^{(m)}\\ (`sd_seas`), and `df` (if supplied) must all be
positive.

When \\U_m \> 1\\, constraints (Section [5.1.2](#sec:constraints)) can
be applied.

#### 5.15.2 Forecasting

\\\begin{align} \alpha\_{u,V_m+h}^{(m)} & \sim \text{N}(2
\alpha\_{u,V_m+h-1}^{(m)} - \alpha\_{u,V_m+h-2}^{(m)}, \tau_m^2) \\
\lambda\_{u,V_m+h}^{(m)} & = -\sum\_{s=1}^{S_m-1}
\lambda\_{u,V_m+h-s}^{(m)}, \quad V_m + h = S_m,\\ 2S_m, \cdots \\
\lambda\_{u,V_m+h}^{(m)} & \sim \text{N}(\lambda\_{u,V_m+h-S_m}^{(m)},
\omega_m^2), \quad \text{otherwise} \\ \beta\_{u,V_m+h}^{(m)} & =
\alpha\_{u,V_m+h}^{(m)} + \lambda\_{u,V_m+h}^{(m)} \end{align}\\

where \\h = 1, \cdots, H\\.

#### 5.15.3 Code

    RW2_Seas(n_seas,
             s_seas,
             s = 1,
             sd = 1,
             sd_slope = 1,
             sd_seas = 1,
             along = NULL,
             con = c("none", "by"),
             df = NULL)

- `n_seas` is \\S_m\\
- `s` is \\A\_{\tau}^{(m)}\\
- `sd` is \\A_0^{(m)}\\
- `sd_slope` is \\A\_{\eta}^{(m)}\\
- `s_seas` is \\A\_{\omega}^{(m)}\\
- `sd_seas` is \\A\_{\lambda}^{(m)}\\
- `along` used to identify ‘along’ and ‘by’ dimensions
- if `con` is `"by"`, sum-to-zero constraints are applied
- `df` is \\\nu_m\\. The default, `NULL`, gives normal innovations. A
  non-`NULL` value gives t-distributed innovations to the random walk
  component (Section [5.1.3](#sec:t-innov)).

### 5.16 Lin_AR()

#### 5.16.1 Model

\\\begin{align} \beta\_{u,v}^{(m)} & = \alpha\_{u,v}^{(m)} +
\epsilon\_{u,v}^{(m)} \\ \alpha\_{u,v}^{(m)} & = \left(v - \frac{V_m +
1}{2}\right) \eta_u^{(m)} \\ \eta_u^{(m)} & \sim
\text{N}\left(B\_{\eta}^{(m)}, (A\_{\eta}^{(m)})^2\right)\\
\epsilon\_{u,v}^{(m)} & \sim \text{N}\left(\phi_1^{(m)}
\epsilon\_{u,v-1}^{(m)} + \cdots + \phi\_{K_m}^{(m)}
\epsilon\_{u,v-{K_m}}^{(m)}, \omega_m^2\right), \quad v = K_m + 1,
\cdots, V_m \end{align}\\

where \\V_m \ge K_m + 1\\.

Note that \\\sum\_{v=1}^{V_m} \alpha\_{u,v}^{(m)} = 0\\.

Internally, TMB uses the Durbin-Levinson recursion, under the assumption
of stationarity, to derive values for \\\epsilon\_{u,v}^{(m)}\\, \\v =
1, \cdots, K_m\\, and for \\\omega_m\\. This gives every term
\\\epsilon\_{u,v}^{(m)}\\ the same marginal variance. We denote this
marginal variance \\\tau_m^2\\, and assign it a prior \\\begin{equation}
\tau_m \sim \text{N}^+(0, (A\_{\tau}^{(m)})^2). \end{equation}\\ The
coefficients \\\phi_1^{(m)}, \cdots, \phi\_{K_m}^{(m)}\\ are derived
from partial autocorrelations \\r_1^{(m)}, \cdots, r\_{K_m}^{(m)}\\, as
described in Section [5.8](#sec:pr-ar), which guarantees stationarity.
The innovation variance is \\\begin{equation} \omega_m^2 = \tau_m^2
\prod\_{k=1}^{K_m} \left(1 - (r_k^{(m)})^2\right). \end{equation}\\ Each
of the \\r_k^{(m)}\\ has prior \\\begin{equation} \frac{r_k^{(m)} +
1}{2} \sim \text{Beta}(S_1^{(m)}, S_2^{(m)}). \end{equation}\\

When \\U_m \> 1\\, constraints (Section [5.1.2](#sec:constraints)) can
be applied.

#### 5.16.2 Forecasting

\\\begin{align} \beta\_{u, V_m + h}^{(m)} & = \left(\frac{V_m - 1}{2}+
h\right) \eta_u^{(m)} + \epsilon\_{u,V_m+h}^{(m)} \\
\epsilon\_{u,V_m+h}^{(m)} & \sim \text{N}\left(\phi_1^{(m)}
\epsilon\_{u,V_m + h - 1}^{(m)} + \cdots + \phi\_{K_m}^{(m)}
\epsilon\_{u,V_m+h-K_m}^{(m)}, \omega_m^2\right) \end{align}\\

where \\h = 1, \cdots, H\\.

#### 5.16.3 Code

    Lin_AR(n_coef = 2,
           s = 1,
           shape1 = 5,
           shape2 = 5,
           mean_slope = 0,
           sd_slope = 1,
           along = NULL,
           con = c("none", "by"))

- `n_coef` is \\K_m\\
- `s` is \\A\_{\tau}^{(m)}\\
- `shape1` is \\S_1^{(m)}\\
- `shape2` is \\S_2^{(m)}\\
- `mean_slope` is \\B\_{\eta}^{(m)}\\
- `sd_slope` is \\A\_{\eta}^{(m)}\\
- `along` is used to identify ‘along’ and ‘by’ variables
- if `con` is `"by"`, sum-to-zero constraints are applied

### 5.17 Lin_AR1()

#### 5.17.1 Model

\\\begin{align} \beta\_{u,v}^{(m)} & = \alpha\_{u,v}^{(m)} +
\epsilon\_{u,v}^{(m)} \\ \alpha\_{u,v}^{(m)} & = \left(v - \frac{V_m +
1}{2}\right) \eta_u^{(m)} \\ \eta_u^{(m)} & \sim
\text{N}\left(B\_{\eta}^{(m)}, (A\_{\eta}^{(m)})^2\right)\\
\epsilon\_{u,1}^{(m)} & \sim \text{N}\left(0, \tau_m^2 \right) \\
\epsilon\_{u,v}^{(m)} & \sim \text{N}\left(\phi_m
\epsilon\_{u,v-1}^{(m)}, (1 - \phi_m^2) \tau_m^2 \right), \quad v = 2,
\cdots, V_m \\ \phi_m & = a\_{0,m} + (a\_{1,m} - a\_{0,m})
\phi_m^{\prime} \\ \phi_m^{\prime} & \sim \text{Beta}(S_1^{(m)},
S_2^{(m)}) \\ \tau_m & \sim \text{N}^+\left(0,
(A\_{\tau}^{(m)})^2\right). \end{align}\\

where \\V_m \ge 2\\.

Note that \\\sum\_{v=1}^{V_m} \alpha\_{u,v}^{(m)} = 0\\.

We require that \\-1 \le a\_{0,m} \< a\_{1,m} \le 1\\. The coefficient
\\\phi_m\\ lies strictly between these bounds.

When \\U_m \> 1\\, constraints (Section [5.1.2](#sec:constraints)) can
be applied.

#### 5.17.2 Forecasting

\\\begin{align} \beta\_{u, V_m + h}^{(m)} & = \left(\frac{V_m - 1}{2}+
h\right) \eta_u^{(m)} + \epsilon\_{u,V_m+h}^{(m)} \\
\epsilon\_{u,V_m+h}^{(m)} & \sim \text{N}\left(\phi_m \epsilon\_{u,V_m +
h - 1}^{(m)}, (1 - \phi_m^2) \tau_m^2\right) \end{align}\\

where \\h = 1, \cdots, H\\.

#### 5.17.3 Code

    Lin_AR1(s = 1,
            shape1 = 5,
            shape2 = 5,
        min = 0.8,
        max = 0.98,
            mean_slope = 0,
            sd_slope = 1,
            along = NULL,
        con = c("none", "by"))

- `s` is \\A\_{\tau}^{(m)}\\
- `shape1` is \\S_1^{(m)}\\
- `shape2` is \\S_2^{(m)}\\
- `min` is \\a\_{0,m}\\
- `max` is \\a\_{1,m}\\
- `mean_slope` is \\B\_{\eta}^{(m)}\\
- `sd_slope` is \\A\_{\eta}^{(m)}\\
- `along` is used to identify ‘along’ and ‘by’ variables
- if `con` is `"by"`, sum-to-zero constraints are applied

### 5.18 Sp()

#### 5.18.1 Model

Penalised spline (P-spline)

\\\begin{equation} \pmb{\beta}\_u^{(m)} = \pmb{B}^{(m)}
\pmb{\alpha}\_u^{(m)}, \quad u = 1, \cdots, U_m \end{equation}\\ where
\\\pmb{\beta}\_u^{(m)}\\ is the subvector of \\\pmb{\beta}^{(m)}\\
composed of elements from the \\u\\th combination of the ‘by’ variables,
\\\pmb{B}^{(m)}\\ is a \\V_m \times K_m\\ matrix of B-splines, and
\\\pmb{\alpha}\_u^{(m)}\\ has a second-order random walk prior (Section
[5.5](#sec:pr-rw2)).

\\\pmb{B}^{(m)} = (\pmb{b}\_1^{(m)}(\pmb{v}), \cdots,
\pmb{b}\_{K_m}^{(m)}(\pmb{v}))\\, with \\\pmb{v} = (1, \cdots,
V_m)^{\top}\\. The B-splines are centered, so that \\\pmb{1}^{\top}
\pmb{b}\_k^{(m)}(\pmb{v}) = 0\\, \\k = 1, \cdots, K_m\\.

where \\V_m \ge 4\\.

\\K_m\\ (`n_comp`) must be at least 4.

#### 5.18.2 Forecasting

Terms with a
[`Sp()`](https://bayesiandemography.github.io/bage/reference/Sp.md)
prior cannot be forecasted.

#### 5.18.3 Code

    Sp(n_comp = NULL,
       s = 1,
       sd = 1,
       sd_slope = 1,
       along = NULL,
       con = c("none", "by"))

- `n_comp` is \\K_m\\. Defaults to \\\max(\lceil 0.7 V_m \rceil, 4)\\.
- `s` is the \\A\_{\tau}^{(m)}\\ from the second-order random walk
  prior. Defaults to 1.
- `sd` is the \\A_0^{(m)}\\ from the second-order random walk prior.
  Defaults to 1.
- `sd_slope` is the \\A\_{\eta}^{(m)}\\ from the second-order random
  walk prior. Defaults to 1.
- `along` is used to identify ‘along’ and ‘by’ variables
- if `con` is `"by"`, sum-to-zero constraints are applied.

### 5.19 SVD()

#### 5.19.1 Model

**Age but no sex or gender**

Let \\\pmb{\beta}\_u^{(m)}\\ be the age effect for the \\u\\th
combination of the ‘by’ variables. With an SVD prior, \\\begin{equation}
\pmb{\beta}\_u^{(m)} = \pmb{F}^{(m)} \pmb{\alpha}\_u^{(m)} +
\pmb{g}^{(m)}, \quad u = 1, \cdots, U_m \end{equation}\\ where
\\\pmb{F}^{(m)}\\ is a \\V_m \times K_m\\ matrix, and \\\pmb{g}^{(m)}\\
is a vector with \\V_m\\ elements. Both are taken from a scaled singular
value decomposition (SVD) of an external dataset of age-specific values
for all sexes/genders combined. The construction is described in
Appendix [14.2](#app:svd). The scaled SVD retains \\K \ge K_m\\
components. \\\pmb{F}^{(m)}\\ is formed from the first \\K_m\\ of those
components, and \\\pmb{g}^{(m)}\\ is the offset calculated from the same
\\K_m\\ components. The centering and scaling used in the construction
allow use of the simple prior \\\begin{equation} \alpha\_{u,k}^{(m)}
\sim \text{N}(0, 1), \quad u = 1, \cdots, U_m, k = 1, \cdots, K_m.
\end{equation}\\

**Joint model of age and sex/gender**

In the joint model, vector \\\pmb{\beta}\_u^{(m)}\\ represents the
interaction between age and sex/gender for the \\u\\th combination of
the ‘by’ variables. Matrix \\\pmb{F}^{(m)}\\ and vector
\\\pmb{g}^{(m)}\\ are calculated from data that separate sexes/genders,
using the first \\K_m\\ components of that decomposition. The model is
otherwise unchanged.

**Independent models for each sex/gender**

In the independent model, vector \\\pmb{\beta}\_{s,u}^{(m)}\\ represents
age effects for sex/gender \\s\\ and the \\u\\th combination of the ‘by’
variables, and we have \\\begin{equation} \pmb{\beta}\_{s,u}^{(m)} =
\pmb{F}\_s^{(m)} \pmb{\alpha}\_{s,u}^{(m)} + \pmb{g}\_s^{(m)}, \quad s =
1, \cdots, S; \quad u = 1, \cdots, U_m \end{equation}\\ Matrix
\\\pmb{F}\_s^{(m)}\\ and vector \\\pmb{g}\_s^{(m)}\\ are calculated from
the data for sex/gender \\s\\, using the first \\K_m\\ components of
that sex-specific decomposition. The prior is \\\begin{equation}
\alpha\_{s,u,k}^{(m)} \sim \text{N}(0, 1), \quad s = 1, \cdots, S; \quad
u = 1, \cdots, U_m; \quad k = 1, \cdots, K_m. \end{equation}\\

#### 5.19.2 Forecasting

Terms with an SVD prior cannot be forecasted.

#### 5.19.3 Code

    SVD(ssvd,
        v = NULL,
        n_comp = 3,
        indep = TRUE)

where - `ssvd` holds the scaled SVD. It stores the components and an
offset for each component count from 1 up to the number stored. - `v` is
the version of `ssvd` to use, with `NULL` giving the latest - `n_comp`
is \\K_m\\. The default is 3. - `indep` determines whether an
independent or joint model is used if the term being modelled contains a
sex or gender variable.

### 5.20 SVD_RW()

#### 5.20.1 Model

The
[`SVD_RW()`](https://bayesiandemography.github.io/bage/reference/SVD_AR.md)
prior is identical to the
[`SVD()`](https://bayesiandemography.github.io/bage/reference/SVD.md)
prior except that the coefficients evolve over time, following
independent random walks. For instance, in the combined-sex/gender and
joint models with \\K_m\\ SVD components,

\\\begin{align} \pmb{\beta}\_{u,t}^{(m)} & = \pmb{F}^{(m)}
\pmb{\alpha}\_{u,t}^{(m)} + \pmb{g}^{(m)} \\ \alpha\_{u,k,1}^{(m)} &
\sim \text{N}(0, (A_0^{(m)})^2), \\ \alpha\_{u,k,t}^{(m)} & \sim
\text{N}(\alpha\_{u,k,t-1}^{(m)}, \tau_m^2), \quad t = 2, \cdots, T \\
\tau_m & \sim \text{N}^+\left(0, (A\_{\tau}^{(m)})^2\right)
\end{align}\\

where \\T \ge 2\\.

#### 5.20.2 Forecasting

\\\begin{align} \alpha\_{u,k,T+h}^{(m)} & \sim
\text{N}(\alpha\_{u,k,T+h-1}^{(m)}, \tau_m^2) \\
\pmb{\beta}\_{u,T+h}^{(m)} & = \pmb{F}^{(m)}
\pmb{\alpha}\_{u,T+h}^{(m)} + \pmb{g}^{(m)} \end{align}\\

where \\h = 1, \cdots, H\\.

#### 5.20.3 Code

    SVD_RW(ssvd,
           v = NULL,
           n_comp = 3,
           indep = TRUE,
           s = 1,
           sd = 1,
           con = c("none", "by"),
           df = NULL)

where

- `ssvd` holds the scaled SVD. It stores the components and an offset
  for each component count from 1 up to the number stored.
- `v` is the version of `ssvd` to use, with `NULL` giving the latest
- `n_comp` is \\K_m\\
- `indep` determines whether an independent or joint model will be used
  if the term being modelled contains a sex or gender variable.
- `s` is \\A\_{\tau}^{(m)}\\
- `sd` is \\A_0^{(m)}\\
- `df` is \\\nu_m\\. The default, `NULL`, gives normal innovations. If
  `df` is supplied, the normal distributions for
  \\\alpha\_{u,k,t}^{(m)}\\, \\t \ge 2\\, are replaced by t
  distributions with \\\nu_m\\ degrees of freedom, in the model and in
  forecasts (Section [5.1.3](#sec:t-innov)).

### 5.21 SVD_RW2(), SVD_DRW(), SVD_DRW2(), SVD_Lin(), SVD_AR(), SVD_AR1()

The
[`SVD_RW2()`](https://bayesiandemography.github.io/bage/reference/SVD_AR.md),
[`SVD_DRW()`](https://bayesiandemography.github.io/bage/reference/SVD_AR.md),
[`SVD_DRW2()`](https://bayesiandemography.github.io/bage/reference/SVD_AR.md),
[`SVD_Lin()`](https://bayesiandemography.github.io/bage/reference/SVD_AR.md),
[`SVD_AR()`](https://bayesiandemography.github.io/bage/reference/SVD_AR.md)
and
[`SVD_AR1()`](https://bayesiandemography.github.io/bage/reference/SVD_AR.md)
priors have the same structure as the
[`SVD_RW()`](https://bayesiandemography.github.io/bage/reference/SVD_AR.md)
prior, but with
[`RW2()`](https://bayesiandemography.github.io/bage/reference/RW2.md),
[`DRW()`](https://bayesiandemography.github.io/bage/reference/DRW.md),
[`DRW2()`](https://bayesiandemography.github.io/bage/reference/DRW2.md),
[`Lin()`](https://bayesiandemography.github.io/bage/reference/Lin.md),
[`AR()`](https://bayesiandemography.github.io/bage/reference/AR.md), and
[`AR1()`](https://bayesiandemography.github.io/bage/reference/AR1.md)
priors for the along dimension taking the place of the
[`RW()`](https://bayesiandemography.github.io/bage/reference/RW.md)
prior.
[`SVD_RW2()`](https://bayesiandemography.github.io/bage/reference/SVD_AR.md),
[`SVD_DRW()`](https://bayesiandemography.github.io/bage/reference/SVD_AR.md),
and
[`SVD_DRW2()`](https://bayesiandemography.github.io/bage/reference/SVD_AR.md)
also have a `df` argument (Section [5.1.3](#sec:t-innov)).

The time dimension must have length at least

- 3 for
  [`SVD_RW2()`](https://bayesiandemography.github.io/bage/reference/SVD_AR.md)
  and
  [`SVD_DRW2()`](https://bayesiandemography.github.io/bage/reference/SVD_AR.md)
- 2 for
  [`SVD_DRW()`](https://bayesiandemography.github.io/bage/reference/SVD_AR.md)
  and
  [`SVD_Lin()`](https://bayesiandemography.github.io/bage/reference/SVD_AR.md)
- `n_coef + 1` for
  [`SVD_AR()`](https://bayesiandemography.github.io/bage/reference/SVD_AR.md)
- 2 for
  [`SVD_AR1()`](https://bayesiandemography.github.io/bage/reference/SVD_AR.md).

### 5.22 Known

#### 5.22.1 Model

Elements of \\\pmb{\beta}^{(m)}\\ are treated as known with certainty.

#### 5.22.2 Forecasting

Terms with
[`Known()`](https://bayesiandemography.github.io/bage/reference/Known.md)
priors cannot be forecasted.

#### 5.22.3 Code

    Known(values)

- `values` is a vector containing the \\\beta_j^{(m)}\\.

## 6 Covariates

### 6.1 Model

Covariates enter the model for the mean through the term
\\\pmb{Z}\pmb{\zeta}\\ in equation [(4.1)](#eq:means). The matrix
\\\pmb{Z}\\ has one row for each of the \\n\\ processed cells (Section
[2.2](#sec:data-proc)) and \\P\\ columns. It is built from the one-sided
formula passed to
[`set_covariates()`](https://bayesiandemography.github.io/bage/reference/set_covariates.md).
That formula has no intercept column: the intercept is already the term
\\\beta^{(0)}\\. Every variable in the formula is a column of the raw
data (Section [2.1](#sec:data-raw)), and is observed in every processed
cell. The formula does not include the outcome, the exposure or weights,
or a variable that is already used in the model formula.

\\\pmb{Z}\\ is constructed in two steps. First, every numeric variable
in the formula is standardized, using all \\n\\ processed cells (Section
[2.2](#sec:data-proc)). Second, the formula is expanded into a model
matrix. Categorical variables become indicator columns, and interactions
are formed from these columns.

#### 6.1.1 Numeric variables

Let \\x_1,\ldots,x_n\\ be a numeric covariate. Its mean and standard
deviation in the estimation data are

\\\begin{align} \bar{x} &= \frac{1}{n}\sum\_{i=1}^n x_i, \\ s_x &=
\sqrt{\frac{1}{n-1}\sum\_{i=1}^n (x_i - \bar{x})^2}. \end{align}\\

The standard deviation \\s_x\\ must be positive. The standardized values
are

\\\begin{equation} z_i = \frac{x_i - \bar{x}}{s_x}, \quad i =
1,\ldots,n. \end{equation}\\

The standardized covariate has mean 0 and standard deviation 1 in the
estimation data. The constants \\\bar{x}\\ and \\s_x\\ are calculated
once, from the estimation data. If the formula transforms a numeric
variable, as in `log(income)`, the transformation is applied to these
standardized values.

#### 6.1.2 Categorical variables

A categorical covariate with \\C\\ levels contributes \\C-1\\ columns,
using treatment contrasts. The first level is omitted. For each
remaining level, the column contains 1 in cells where the covariate
equals that level and 0 otherwise.

The omitted level is determined as follows.

- A factor, including an ordered factor, uses its existing levels, and
  the first of those levels is omitted.
- A character variable is converted to a factor whose levels are the
  distinct values in alphabetical order, and the first of those levels
  is omitted.
- A logical variable is treated as categorical, with `FALSE` before
  `TRUE`. Its single column equals 1 when the value is `TRUE`.

#### 6.1.3 Interactions

Interactions are formed after numeric variables have been standardized
and categorical variables have been expanded into indicators. The
interaction between a numeric covariate and a level of a categorical
covariate is the product of the standardized value and the indicator for
that level. That product is a column of \\\pmb{Z}\\ in its own right.

#### 6.1.4 Coefficients

The columns of \\\pmb{Z}\\ are the columns of this model matrix, in the
order produced by the formula. The coefficients are independent,

\\\begin{equation} \zeta_p \sim \text{N}(0, 1), \quad p = 1,\ldots,P.
\end{equation}\\

### 6.2 Forecasting

Adding the future period does not change the standardized covariates or
the coefficient estimates from the original fit. The values \\\bar{x}\\
and \\s_x\\, the category levels, and \\\pmb{\zeta}\\ remain those
calculated from the estimation data.

The future period adds rows to \\\pmb{Z}\\. The unstandardized covariate
values used to form those rows are obtained in one of two ways.

`newdata` is a data frame with one row for each future cell. It must
include every classifying variable from the model formula and every
variable from the covariate formula. For each of these variables except
time, every value in `newdata` must already occur in that same variable
in the estimation data. The comparison is made separately for each
variable, so a future row may combine values that never occur together
in the estimation data. The time values must be absent from the
estimation data. The outcome, the exposure or weights, and any other
column may contain values that do not occur in the estimation data. The
covariate values may vary with time. These unstandardized values are
used to form the future rows of \\\pmb{Z}\\.

`labels` copies the values from the estimation data. Copying is possible
only when, within each combination of the classifying variables other
than time, the covariates take a single value. Copying is not possible
when time is the only classifying variable.

Under either route, every value of a covariate in the future data
already occurs in that same covariate in the estimation data. `newdata`
checks each covariate separately, so the covariate values in one future
row can form a combination that does not occur in the estimation data.
`labels` copies an entire covariate row from the estimation data, so the
combination of covariate values within a non-time cell is a historical
combination as well.

The future rows of \\\pmb{Z}\\ are formed from these unstandardized
values by repeating the estimation standardization. A numeric covariate
\\x\\ is transformed to \\(x - \bar{x})/s_x\\, using the estimation
values of \\\bar{x}\\ and \\s_x\\. A transformation in the covariate
formula, such as `log(income)`, is applied to this standardized value. A
categorical covariate uses the treatment coding from the estimation
data, with the same levels, the same omitted level, and the same
columns. A level that is absent from a future row has zeros in its
column. An ordered factor keeps the unordered treatment coding from the
estimation data. An interaction is the product of these columns, and the
product is not standardized again.

Only one of `newdata` and `labels` can be supplied. `newdata` allows
time-varying covariates. Automatic generation through `labels` requires
that the covariates be non-time-varying.

#### 6.2.1 Future cells

A future cell combines one value of each classifying variable in the
model formula. Apart from time, each value must occur in the estimation
data. The time value is a new time. These cells form the largest future
grid. Each term has a coefficient for every combination of the levels of
its own variables, including a combination that does not occur as a row
of the estimation data.

`newdata` selects the future cells. The selection can be any set of
cells from this grid. It can omit a combination that occurs in the
estimation data, and it can include a combination that does not.

`labels` builds the cells from the estimation data. Each future period
contains the combinations of the classifying variables other than time
that occur in the estimation data. A combination of those variables that
does not occur in the estimation data is absent from the future grid.

The examples below use the model formula `deaths ~ age + sex + time` and
the covariate formula `~ income`.

#### 6.2.2 Accepted `newdata`

The estimation data contain

| age | sex | time | income |
|----:|:---:|-----:|-------:|
|   0 |  F  | 2020 |     10 |
|   0 |  M  | 2020 |     12 |
|   5 |  F  | 2021 |     11 |
|   5 |  M  | 2021 |     12 |

and `newdata` is

| age | sex | time | income | deaths | exposure |
|----:|:---:|-----:|-------:|-------:|---------:|
|   0 |  F  | 2022 |     10 |      4 |      100 |
|   5 |  M  | 2022 |     11 |   1000 |       50 |

In the first row, age, sex, and income repeat a combination from the
estimation data, at a new time. In the second row, age 5, sex M, and
income 11 each occur in the estimation data, but not together: income 11
occurs only for age 5 and sex F. The outcome and exposure need not have
occurred before.

#### 6.2.3 Rejected `newdata`

With the same estimation data, each of these is rejected:

| age | sex | time | income | Reason |
|---:|:--:|---:|---:|:---|
| 10 | F | 2022 | 10 | The value 10 for `age` does not occur in the estimation data. |
| 0 | F | 2022 | 15 | The value 15 for `income` does not occur in the estimation data. |
| 0 | F | 2021 | 10 | The time 2021 occurs in the estimation data. |

A `newdata` that omits `age` or `income` is also rejected.

#### 6.2.4 Estimation data for which `labels` can be used

Within each combination of age and sex, `income` takes one value:

| age | sex | time | income |
|----:|:---:|-----:|-------:|
|   0 |  F  | 2020 |     10 |
|   0 |  F  | 2021 |     10 |
|   0 |  M  | 2020 |     12 |
|   0 |  M  | 2021 |     12 |

Supplying the label 2022 copies those rows:

| age | sex | time | income |
|----:|:---:|-----:|-------:|
|   0 |  F  | 2022 |     10 |
|   0 |  M  | 2022 |     12 |

#### 6.2.5 Estimation data for which `labels` is rejected

Here age 0 and sex F have incomes 10 and 11, so the future value of
`income` cannot be copied:

| age | sex | time | income |
|----:|:---:|-----:|-------:|
|   0 |  F  | 2020 |     10 |
|   0 |  F  | 2021 |     11 |
|   0 |  M  | 2020 |     12 |
|   0 |  M  | 2021 |     12 |

`labels` is also rejected when time is the only classifying variable, as
in `deaths ~ time`, even if `income` is constant:

| time | income |
|-----:|-------:|
| 2020 |     10 |
| 2021 |     10 |

### 6.3 Code

    set_covariates(mod, formula)

- `mod` Object of class `"bage_mod"`
- `formula` One-sided R formula describing the covariates to be used

## 7 Prior for dispersion terms

### 7.1 Model

The model has a single dispersion parameter \\\xi\\. When \\\mu\_{\xi}
\> 0\\, this parameter has an exponential distribution parameterised by
its mean, \\\begin{equation} \xi \sim \text{Exp}(\mu\_{\xi}),
\end{equation}\\ with density \\\begin{equation} p(\xi) =
\frac{1}{\mu\_{\xi}}\exp\left(\frac{-\xi}{\mu\_{\xi}}\right).
\end{equation}\\ The default value is \\\mu\_{\xi} = 1\\.

In a Poisson or binomial model, \\\mu\_{\xi}\\ can be set to 0. The
exponential density is then omitted and \\\xi\\ is fixed at 0, which
gives the Poisson likelihood of Section [3.1](#sec:pois) or the binomial
likelihood of Section [3.2](#sec:binom).

In a normal model, \\\xi\\ is the standard deviation on the standardized
scale of Section [3.3](#sec:norm), and \\\mu\_{\xi}\\ must be positive.

### 7.2 Code

    set_disp(mean = 1)

- `mean` is \\\mu\_{\xi}\\. For a Poisson or binomial model it can be 0,
  which fixes \\\xi\\ at 0. For a normal model it must be positive.

## 8 Data models

### 8.1 Overview

A model can include one data model, applied either to the outcome or to
the exposure. The same model can also include a confidentialization
procedure. The true outcome or the true exposure is integrated out of
the likelihood, so that it does not appear as a parameter for each cell.
Table [8.1](#tab:datamod-symbols) gives the outcome and the exposure
recorded in the raw data, and the outcome and the exposure seen by the
system model, for each combination.

| Confidentialization on outcome | Data model on outcome | Data model on exposure | Outcome recorded in raw data | Exposure recorded in raw data | Outcome seen by system model | Exposure seen by system model |
|----|----|----|----|----|----|----|
| No | No | No | \\y_i\\ | \\w_i\\ | \\y_i\\ | \\w_i\\ |
| Yes | No | No | \\y_i^{\text{con}}\\ | \\w_i\\ | \\y_i\\ | \\w_i\\ |
| No | Yes | No | \\y_i^{\text{obs}}\\ | \\w_i\\ | \\y_i^{\text{true}}\\ | \\w_i\\ |
| Yes | Yes | No | \\y_i^{\text{con}}\\ | \\w_i\\ | \\y_i^{\text{true}}\\ | \\w_i\\ |
| No | No | Yes | \\y_i\\ | \\w_i^{\text{obs}}\\ | \\y_i\\ | \\w_i^{\text{true}}\\ |
| Yes | No | Yes | \\y_i^{\text{con}}\\ | \\w_i^{\text{obs}}\\ | \\y_i\\ | \\w_i^{\text{true}}\\ |

Table 8.1: Outcome and exposure in the raw data and in the system model.
{.table}

When the data model applies to the outcome, \\y_i^{\text{true}}\\ in
Table [8.1](#tab:datamod-symbols) is the outcome from the system model
and \\y_i^{\text{obs}}\\ is the outcome from the data model. When the
data model applies to the exposure, \\w_i^{\text{true}}\\ is the
exposure in the system model and \\w_i^{\text{obs}}\\ is the exposure
from the data model.

Confidentialization is applied to the outcome after any data model has
been applied. The raw outcome in Table [8.1](#tab:datamod-symbols) is
then the confidentialized count \\y_i^{\text{con}}\\.

- If the data model is for the outcome, the count that enters the
  confidentialization procedure is \\y_i^{\text{obs}}\\. In the notation
  of the confidentialization section, \\y_i^{\text{un}} =
  y_i^{\text{obs}}\\. Table [8.1](#tab:datamod-symbols) records this
  case as a raw outcome \\y_i^{\text{con}}\\ and a system-model outcome
  \\y_i^{\text{true}}\\.
- If the data model is for the exposure, Table
  [8.1](#tab:datamod-symbols) records the raw exposure as
  \\w_i^{\text{obs}}\\ and the system-model exposure as
  \\w_i^{\text{true}}\\. The system model supplies the outcome directly.
  The count that enters the confidentialization procedure is that
  outcome, and that outcome is \\y_i^{\text{un}}\\.

The cells used in the likelihood are the filtered rows of Section
[2.2](#sec:data-proc). A model with a data model is not aggregated, so
each such row is a cell. When confidentialization is included, the
outcome in that cell is the raw outcome \\y_i^{\text{con}}\\ in Table
[8.1](#tab:datamod-symbols).

| Model | System model | Data model |
|:---|:--:|:--:|
| Poisson undercount | \\\begin{aligned}y_i^{\text{true}} \sim \text{Poisson}(\gamma_i w_i) \\ \gamma_i \sim \text{Gamma}(\xi^{-1}, (\xi \mu_i)^{-1})\end{aligned}\\ | \\\begin{aligned}y_i^{\text{obs}} \sim \text{Binomial}(y_i^{\text{true}}, \pi\_{g\[i\]}) \\ \pi_g \sim \text{Beta}(m_g/d_g, (1-m_g)/d_g)\end{aligned}\\ |
| Poisson overcount | \\\begin{aligned}y_i^{\text{true}} \sim \text{Poisson}(\gamma_i w_i) \\ \gamma_i \sim \text{Gamma}(\xi^{-1}, (\xi \mu_i)^{-1})\end{aligned}\\ | \\\begin{aligned}y_i^{\text{obs}} = y_i^{\text{true}} + \epsilon_i \\ \epsilon_i \sim \text{Poisson}(\kappa\_{g\[i\]} \gamma_i w_i) \\ \kappa_g \sim \text{Gamma}(1/d_g, 1/(m_g d_g))\end{aligned}\\ |
| Poisson miscount | \\\begin{aligned}y_i^{\text{true}} \sim \text{Poisson}(\gamma_i w_i) \\ \gamma_i \sim \text{Gamma}(\xi^{-1}, (\xi \mu_i)^{-1})\end{aligned}\\ | \\\begin{aligned}y_i^{\text{obs}} = u_i + v_i \\ u_i \sim \text{Binomial}(y_i^{\text{true}}, \pi\_{g\[i\]}) \\ v_i \sim \text{Poisson}(\kappa\_{h\[i\]} \gamma_i w_i) \\ \pi_g \sim \text{Beta}(m_g^{(\pi)}/d_g^{(\pi)}, (1-m_g^{(\pi)})/d_g^{(\pi)}) \\ \kappa_h \sim \text{Gamma}(1/d_h^{(\kappa)}, 1/(m_h^{(\kappa)} d_h^{(\kappa)}))\end{aligned}\\ |
| Poisson noise | \\ y_i^{\text{true}} \sim \text{Poisson}(\mu_i w_i) \\ | \\\begin{aligned}y_i^{\text{obs}} = y_i^{\text{true}} + \epsilon_i \\ \epsilon_i \sim \text{Skellam}(s\_{g\[i\]}^2/2, s\_{g\[i\]}^2/2)\end{aligned}\\ |
| Poisson exposure | \\ y_i \sim \text{Poisson}(\mu_i w_i^{\text{true}}) \\ | \\\begin{aligned}w_i^{\text{obs}} \sim \text{InvGamma}(2 + d\_{g\[i\]}^{-1}, \\ \[1 + d\_{g\[i\]}^{-1}\] w_i^{\text{true}})\end{aligned}\\ |
| Binomial undercount | \\ y_i^{\text{true}} \sim \text{Binomial}(w_i, \mu_i) \\ | \\\begin{aligned}y_i^{\text{obs}} \sim \text{Binomial}(y_i^{\text{true}}, \pi\_{g\[i\]}) \\ \pi_g \sim \text{Beta}(m_g/d_g, (1-m_g)/d_g)\end{aligned}\\ |
| Normal noise | \\ y_i^{\text{true}} \sim \text{N}(\gamma_i, w_i^{-1}\sigma^2) \\ | \\\begin{aligned}y_i^{\text{obs}} = y_i^{\text{true}} + \epsilon_i \\ \epsilon_i \sim \text{N}(0, s\_{g\[i\]}^2)\end{aligned}\\ |

Table 8.2: System models and data models {.table}

### 8.2 Poisson with undercount in outcome variable

#### 8.2.1 System model

\\\begin{align} y_i^{\text{true}} & \sim \text{Poisson}(\gamma_i w_i)
\tag{8.1} \\ \gamma_i & \sim \text{Gamma}(\xi^{-1}, (\mu_i \xi)^{-1})
\end{align}\\ with possibility that \\\xi \equiv 0\\ so that
\\\begin{equation} y_i^{\text{true}} \sim \text{Poisson}(\mu_i w_i)
\end{equation}\\

#### 8.2.2 Data model

\\\begin{align} y_i^{\text{obs}} & \sim
\text{Binomial}(y_i^{\text{true}}, \pi\_{g\[i\]}) \tag{8.2} \\ \pi_g &
\sim \text{Beta}\left(\frac{m_g}{d_g}, \frac{1 - m_g}{d_g}\right)
\end{align}\\ where \\m_g\\ is the mean and \\d_g\\ is the dispersion
supplied by the user, with \\0 \< m_g \< 1\\ and \\d_g \> 0\\. The index
\\g\\ labels the groups formed by the classifying variables in that
prior. With no classifying variables, every cell belongs to one group.

#### 8.2.3 Combined model seen by TMB

\\\begin{align} y_i^{\text{obs}} & \sim \begin{cases}
\text{NegBinom}\left(\xi^{-1}, \[1 + \pi\_{g\[i\]} \mu_i w_i
\xi\]^{-1}\right) & \xi \> 0 \\ \text{Poisson}(\pi\_{g\[i\]} \mu_i w_i)
& \xi \equiv 0 \end{cases} \\ z_g & \sim \text{N}(0, 1) \\ u_g & =
F\_{\text{N}(0,1)}(z_g) \\ \pi_g & = F\_{\text{Beta}(m_g/d_g,\\
(1-m_g)/d_g)}^{-1}(u_g) \end{align}\\

We use the normally-distributed latent variable \\z_g\\ and then
transform to calculate the density for \\\pi_g\\ because TMB is only
able to safely integrate out normally-distributed latent variables.

#### 8.2.4 Obtaining \\y_i^{\text{true}}\\

Draw \\\begin{equation} x_i = y_i^{\text{true}} - y_i^{\text{obs}} \sim
\begin{cases} \text{NegBinom}\left(y_i^{\text{obs}} + \xi^{-1},
\frac{1 + \pi\_{g\[i\]} \mu_i w_i \xi}{1 + \mu_i w_i \xi} \right) & \xi
\> 0 \\ \text{Poisson}(\[1-\pi\_{g\[i\]}\] \mu_i w_i) & \xi \equiv 0
\end{cases} \end{equation}\\ then set \\y_i^{\text{true}} =
y_i^{\text{obs}} + x_i\\.

Appendix [14.3](#app:datamod) has the derivation.

### 8.3 Poisson with overcount in outcome variable

#### 8.3.1 System model

\\\begin{align} y_i^{\text{true}} & \sim \text{Poisson}(\gamma_i w_i)
\tag{8.1} \\ \gamma_i & \sim \text{Gamma}(\xi^{-1}, (\mu_i \xi)^{-1})
\end{align}\\ with possibility that \\\xi \equiv 0\\ so that
\\\begin{equation} y_i^{\text{true}} \sim \text{Poisson}(\mu_i w_i)
\end{equation}\\

#### 8.3.2 Data model

\\\begin{align} y_i^{\text{obs}} & = y_i^{\text{true}} + \epsilon_i \\
\epsilon_i & \sim \text{Poisson}(\kappa\_{g\[i\]} \gamma_i w_i)
\tag{8.3} \\ \kappa_g & \sim \text{Gamma}\left(\frac{1}{d_g},
\frac{1}{m_g d_g}\right) \end{align}\\ where \\m_g\\ is the mean and
\\d_g\\ is the dispersion supplied by the user, with \\m_g \> 0\\ and
\\d_g \> 0\\. The index \\g\\ labels the groups formed by the
classifying variables in that prior. With no classifying variables,
every cell belongs to one group.

#### 8.3.3 Combined model seen by TMB

\\\begin{align} y_i^{\text{obs}} & \sim \begin{cases}
\text{NegBinom}\left(\xi^{-1}, \[1 + (1 + \kappa\_{g\[i\]}) \mu_i w_i
\xi\]^{-1}\right) & \xi \> 0 \\ \text{Poisson}(\[1 +
\kappa\_{g\[i\]}\]\mu_i w_i) & \xi \equiv 0 \end{cases} \\ z_g & \sim
\text{N}(0, 1) \\ u_g & = F\_{\text{N}(0,1)}(z_g) \\ \kappa_g & =
F\_{\text{Gamma}(1/d_g,\\ 1/(m_g d_g))}^{-1}(u_g) \end{align}\\

We use the normally-distributed latent variable \\z_g\\ and then
transform to calculate the density for \\\kappa_g\\ because TMB is only
able to safely integrate out normally-distributed latent variables.

#### 8.3.4 Obtaining \\y_i^{\text{true}}\\

\\\begin{equation} y_i^{\text{true}} \mid y_i^{\text{obs}},
\kappa\_{g\[i\]}, \mu_i, \xi, w_i \sim
\text{Binomial}\left(y_i^{\text{obs}}, \frac{1}{1 +
\kappa\_{g\[i\]}}\right) \end{equation}\\

Appendix [14.3](#app:datamod) has the derivation.

### 8.4 Poisson with undercount and overcount in outcome variable

#### 8.4.1 System model

\\\begin{align} y_i^{\text{true}} & \sim \text{Poisson}(\gamma_i w_i)
\tag{8.1} \\ \gamma_i & \sim \text{Gamma}(\xi^{-1}, (\mu_i \xi)^{-1})
\end{align}\\ with possibility that \\\xi \equiv 0\\ so that
\\\begin{equation} y_i^{\text{true}} \sim \text{Poisson}(\mu_i w_i)
\end{equation}\\

#### 8.4.2 Data model

\\\begin{align} y_i^{\text{obs}} & = u_i + v_i \\ u_i & \sim
\text{Binomial}(y_i^{\text{true}}, \pi\_{g\[i\]}) \tag{8.2} \\ v_i &
\sim \text{Poisson}(\kappa\_{h\[i\]} \gamma_i w_i) \\ \pi_g & \sim
\text{Beta}\left(\frac{m_g^{(\pi)}}{d_g^{(\pi)}}, \frac{1 -
m_g^{(\pi)}}{d_g^{(\pi)}}\right) \\ \kappa_h & \sim
\text{Gamma}\left(\frac{1}{d_h^{(\kappa)}}, \frac{1}{m_h^{(\kappa)}
d_h^{(\kappa)}}\right) \end{align}\\ where \\m_g^{(\pi)}\\ and
\\d_g^{(\pi)}\\ are the mean and dispersion supplied for the inclusion
probability, with \\0 \< m_g^{(\pi)} \< 1\\ and \\d_g^{(\pi)} \> 0\\,
and \\m_h^{(\kappa)}\\ and \\d_h^{(\kappa)}\\ are the mean and
dispersion supplied for the overcount rate, with \\m_h^{(\kappa)} \> 0\\
and \\d_h^{(\kappa)} \> 0\\. The index \\g\\ labels the groups formed by
the classifying variables in the prior for the inclusion probability,
and \\h\\ labels the groups formed by the classifying variables in the
prior for the overcount rate. With no classifying variables, every cell
belongs to one group.

#### 8.4.3 Combined model seen by TMB

\\\begin{align} y_i^{\text{obs}} & \sim \begin{cases}
\text{NegBinom}\left(\xi^{-1}, \[1 + (\pi\_{g\[i\]} +
\kappa\_{h\[i\]})\mu_i w_i \xi\]^{-1}\right) & \xi \> 0 \\
\text{Poisson}(\[\pi\_{g\[i\]} + \kappa\_{h\[i\]}\]\mu_i w_i) & \xi
\equiv 0 \end{cases} \\ z_g^{(\pi)} & \sim \text{N}(0, 1) \\ u_g^{(\pi)}
& = F\_{\text{N}(0,1)}(z_g^{(\pi)}) \\ \pi_g & =
F\_{\text{Beta}(m_g^{(\pi)}/d_g^{(\pi)},\\
(1-m_g^{(\pi)})/d_g^{(\pi)})}^{-1}(u_g^{(\pi)}) \\ z_h^{(\kappa)} & \sim
\text{N}(0, 1) \\ u_h^{(\kappa)} & = F\_{\text{N}(0,1)}(z_h^{(\kappa)})
\\ \kappa_h & = F\_{\text{Gamma}(1/d_h^{(\kappa)},\\ 1/(m_h^{(\kappa)}
d_h^{(\kappa)}))}^{-1}(u_h^{(\kappa)}) \end{align}\\

#### 8.4.4 Obtaining \\y_i^{\text{true}}\\

As shown in Appendix [14.3](#app:datamod), \\\begin{equation} u_i \mid
y_i^{\text{obs}}, \pi\_{g\[i\]}, \kappa\_{h\[i\]}, \mu_i, \xi, w_i \sim
\text{Binomial}\left(y_i^{\text{obs}},
\frac{\pi\_{g\[i\]}}{\pi\_{g\[i\]} + \kappa\_{h\[i\]}}\right)
\end{equation}\\

As also shown in Appendix [14.3](#app:datamod), \\\begin{equation}
y_i^{\text{true}} - u_i \mid u_i, y_i^{\text{obs}}, \pi\_{g\[i\]},
\kappa\_{h\[i\]}, \mu_i, \xi, w_i \sim \begin{cases}
\text{NegBinom}\left(y_i^{\text{obs}} + \xi^{-1}, \frac{1 +
(\pi\_{g\[i\]} + \kappa\_{h\[i\]}) \mu_i w_i \xi}{1 + (1 +
\kappa\_{h\[i\]}) \mu_i w_i \xi} \right) & \xi \> 0 \\
\text{Poisson}(\[1-\pi\_{g\[i\]}\]\mu_i w_i) & \xi \equiv 0 \end{cases}
\end{equation}\\

We can obtain a value for \\y_i^{\text{true}}\\ by drawing a value for
\\u_i\\, then drawing a value for \\x_i = y_i^{\text{true}} - u_i\\,
then setting \\y_i^{\text{true}} = x_i + u_i\\.

### 8.5 Poisson with noise added to outcome variable

#### 8.5.1 System model

Dispersion in rates not permitted.

\\\begin{equation} y_i^{\text{true}} \sim \text{Poisson}(\mu_i w_i)
\end{equation}\\

#### 8.5.2 Data model

\\\begin{align} y_i^{\text{obs}} & = y_i^{\text{true}} + \epsilon_i \\
\epsilon_i & \sim \text{Skellam}(m\_{g\[i\]}, m\_{g\[i\]}) \\
m\_{g\[i\]} & = \frac{1}{2} s\_{g\[i\]}^2 \end{align}\\ where
\\s\_{g\[i\]} \> 0\\ is the standard deviation of the measurement error
supplied by the user. The index \\g\\ labels the groups formed by the
classifying variables in that prior. With no classifying variables,
every cell belongs to one group.

#### 8.5.3 Combined model seen by TMB

\\\begin{equation} y_i^{\text{obs}} \sim \text{Skellam}(\mu_i w_i +
m\_{g\[i\]}, m\_{g\[i\]}) \end{equation}\\

#### 8.5.4 Obtaining \\y_i^{\text{true}}\\

\\\begin{equation} p(y_i^{\text{true}} \mid y_i^{\text{obs}},
m\_{g\[i\]}, \mu_i, w_i) \propto \frac{(\mu_i
w_i)^{y_i^{\text{true}}}}{y_i^{\text{true}}!} \\ I\_{\lvert
y_i^{\text{obs}} - y_i^{\text{true}} \rvert}(2 m\_{g\[i\]})
\end{equation}\\ where \\I\_{\lvert \nu \rvert}(x)\\ is the modified
Bessel function of the first kind. Derivation in Appendix
[14.3](#app:datamod).

The draw from this distribution uses the exact kernel when \\\mu_i w_i
\< 50\\ and \\m\_{g\[i\]} \< 50\\, and a normal approximation otherwise.

### 8.6 Poisson with measurement errors in exposure

#### 8.6.1 System model

Drop gamma errors for rates, and be explicit that outcome depends on
actual exposure: \\\begin{equation} y_i \sim \text{Poisson}(\mu_i
w_i^{\text{true}}) \tag{8.4} \end{equation}\\

#### 8.6.2 Data model

\\\begin{equation} w_i^{\text{obs}} \sim \text{InvGamma}\left(2 +
d\_{g\[i\]}^{-1}, \[1 + d\_{g\[i\]}^{-1}\] w_i^{\text{true}}\right)
\end{equation}\\ where \\c\_{g\[i\]} \> 0\\ is the coefficient of
variation supplied by the user, and \\d\_{g\[i\]} = c\_{g\[i\]}^2\\. The
index \\g\\ labels the groups formed by the classifying variables in
that prior. With no classifying variables, every cell belongs to one
group.

Note that \\\begin{align} E\[w_i^{\text{obs}} \mid w_i^{\text{true}}\] &
= w_i^{\text{true}} \\ \text{var}\[w_i^{\text{obs}} \mid
w_i^{\text{true}}\] & = d\_{g\[i\]} ( w_i^{\text{true}})^2 \\
w_i^{\text{true}} \mid w_i^{\text{obs}} & \sim \text{Gamma}\left(3 +
d\_{g\[i\]}^{-1}, \frac{1 + d\_{g\[i\]}^{-1}}{w_i^{\text{obs}}}\right)
\tag{8.5} \\ E\[w_i^{\text{true}} \mid w_i^{\text{obs}}\] & =
\frac{3d\_{g\[i\]} + 1}{d\_{g\[i\]} + 1} w_i^{\text{obs}} \end{align}\\

[(8.5)](#eq:w-true) is derived in Appendix [14.3](#app:datamod)

#### 8.6.3 Combined model seen by TMB

\\\begin{equation} y_i \sim \text{NegBinom}\left(3 + d\_{g\[i\]}^{-1},
\frac{1 + d\_{g\[i\]}^{-1}}{1 + d\_{g\[i\]}^{-1} + \mu_i
w_i^{\text{obs}}} \right) \end{equation}\\

Note that \\\begin{equation} E\[y_i\] = \left( \frac{3 +
d\_{g\[i\]}^{-1}}{1 + d\_{g\[i\]}^{-1}} \right) \mu_i w_i^{\text{obs}}
\end{equation}\\

#### 8.6.4 Obtaining \\w_i^{\text{true}}\\

Equations [(8.4)](#eq:lik-pois-offset) and [(8.5)](#eq:w-true) imply
\\\begin{equation} w_i^{\text{true}} \sim \text{Gamma}\left(3 +
d\_{g\[i\]}^{-1} + y_i, \frac{1 + d\_{g\[i\]}^{-1}}{w_i^{\text{obs}}} +
\mu_i \right) \end{equation}\\

Note that \\\begin{align} E\[w_i^{\text{true}}\] & = \frac{(3 +
d\_{g\[i\]}^{-1} + y_i) w_i^{\text{obs}}}{1 + d\_{g\[i\]}^{-1} + \mu_i
w_i^{\text{obs}}} \\ & = \lambda_i \hat{w}\_i^{\text{data}} + (1 -
\lambda_i) \hat{w}\_i^{\text{rate}} \end{align}\\ where \\\begin{align}
\hat{w}\_i^{\text{data}} & =\frac{3 + d\_{g\[i\]}^{-1}}{1 +
d\_{g\[i\]}^{-1}} w_i^{\text{obs}} \\ \hat{w}\_i^{\text{rate}} & =
\frac{y_i}{\mu_i} \\ \lambda_i & = \frac{1 + d\_{g\[i\]}^{-1}}{1 +
d\_{g\[i\]}^{-1} + \mu_i w_i^{\text{obs}}}. \end{align}\\

\\\hat{w}\_i^{\text{data}}\\ is an estimate of \\w_i^{\text{true}}\\
derived from the data model, and \\\hat{w}\_i^{\text{rate}}\\ is an
estimate derived from the model for the rates.

### 8.7 Binomial with measurement errors in outcome variable

#### 8.7.1 System model

\\\begin{equation} y_i^{\text{true}} \sim \text{Binomial}(w_i, \mu_i).
\tag{8.6} \end{equation}\\

#### 8.7.2 Data model

\\\begin{align} y_i^{\text{obs}} & \sim
\text{Binomial}(y_i^{\text{true}}, \pi\_{g\[i\]}) \tag{8.7} \\ \pi_g &
\sim \text{Beta}\left(\frac{m_g}{d_g}, \frac{1 - m_g}{d_g}\right)
\end{align}\\ where \\m_g\\ is the mean and \\d_g\\ is the dispersion
supplied by the user, with \\0 \< m_g \< 1\\ and \\d_g \> 0\\. The index
\\g\\ labels the groups formed by the classifying variables in that
prior. With no classifying variables, every cell belongs to one group.

#### 8.7.3 Combined model seen by TMB

\\\begin{align} y_i^{\text{obs}} & \sim \text{Binomial}(w_i,
\pi\_{g\[i\]} \mu_i) \\ z_g & \sim \text{N}(0, 1) \\ u_g & =
F\_{\text{N}(0,1)}(z_g) \\ \pi_g & = F\_{\text{Beta}(m_g/d_g,\\
(1-m_g)/d_g)}^{-1}(u_g) \end{align}\\

We use the normally-distributed latent variable \\z_g\\ and then
transform to calculate the density for \\\pi_g\\ because TMB is only
able to safely integrate out normally-distributed latent variables.

#### 8.7.4 Obtaining \\y_i^{\text{true}}\\

Draw \\\begin{equation} x_i = y_i^{\text{true}} - y_i^{\text{obs}} \sim
\text{Binomial}\left(w_i - y_i^{\text{obs}}, \frac{\[1 - \pi\_{g\[i\]}\]
\mu_i}{1-\pi\_{g\[i\]}\mu_i} \right), \end{equation}\\ then set
\\y_i^{\text{true}} = y_i^{\text{obs}} + x_i\\.

Derivation in Appendix [14.3](#app:datamod).

### 8.8 Normal with noise added to outcome variable

#### 8.8.1 System model

Same as original model, but be explicit that modelling actual outcome,
and scale \\\mu\\ and \\\xi\\ by values calculated from reported rather
than actual \\y_i\\: \\\begin{align} y_i^{\text{true}} & \sim
\text{N}(\gamma_i, w_i^{-1} \sigma^2) \\ \gamma_i & = \bar{y} + s \mu_i
\\ \sigma^2 & = \bar{w} s^2 \xi^2 \end{align}\\ where \\\begin{align}
\bar{y} & = \frac{\sum\_{i=1}^n y_i^{\text{obs}}}{n} \\ s & =
\sqrt{\frac{\sum\_{i=1}^n (y_i^{\text{obs}} - \bar{y})^2}{n-1}} \\
\bar{w} & = \frac{\sum\_{i=1}^n w_i}{n}. \end{align}\\

#### 8.8.2 Data model

\\\begin{equation} y_i^{\text{obs}} \sim \text{N}(y_i^{\text{true}},
s\_{g\[i\]}^2) \end{equation}\\ where values for \\s\_{g\[i\]}\\ are
supplied by the user.

#### 8.8.3 Combined model seen by TMB

\\\begin{equation} \frac{y_i^{\text{obs}} - \bar{y}}{s} \sim
\text{N}\left(\mu_i, \frac{\bar{w} \xi^2}{w_i} +
\frac{s\_{g\[i\]}^2}{s^2}\right) \end{equation}\\

#### 8.8.4 Obtaining \\y_i^{\text{true}}\\

\\\begin{equation} y_i^{\text{true}} \sim
\text{N}\left(\frac{\tau_1}{\tau_1 + \tau_2} \gamma_i +
\frac{\tau_2}{\tau_1 + \tau_2} y_i^{\text{obs}},\quad \frac{1}{\tau_1 +
\tau_2} \right) \end{equation}\\ where \\\tau_1 = w_i \sigma^{-2}\\ and
\\\tau_2 = s\_{g\[i\]}^{-2}\\

## 9 Confidentialization

### 9.1 Random Rounding to Multiples of 3

#### 9.1.1 Procedure

Random rounding to multiples of 3 (RR3) is applied to counts data. Let
\\y_i^{\text{un}}\\ denote the original unconfidentialized count, and
\\y_i^{\text{con}}\\ the confidentialized version. Then, under RR3,

- If \\y_i^{\text{un}} \bmod 3 = 0\\, then \\y_i^{\text{con}} =
  y_i^{\text{un}}\\.
- if \\y_i^{\text{un}} \bmod 3 = 1\\ then \\y_i^{\text{con}} =
  y_i^{\text{un}}-1\\ with probability 2/3, and \\y_i^{\text{con}} =
  y_i^{\text{un}} + 2\\ with probability 1/3;
- if \\y_i^{\text{un}} \bmod 3 = 2\\ then \\y_i^{\text{con}} =
  y_i^{\text{un}}-2\\ with probability 1/3, and \\y_i^{\text{con}} =
  y_i^{\text{un}} + 1\\ with probability 2/3.

#### 9.1.2 Model seen by TMB

\\\begin{align} p\_{\text{con}}(y_i^{\text{con}}) & =
\sum\_{y_i^{\text{un}}} p\_{\text{con}\|\text{un}}(y_i^{\text{con}} \|
y_i^{\text{un}}) p\_{\text{un}}(y_i^{\text{un}}) \\ & = \sum\_{k = -2}^2
p\_{\text{con}\|\text{un}}(y_i^{\text{con}} \| y_i^{\text{con}} + k)
p\_{\text{un}}(y_i^{\text{con}} + k) \end{align}\\ where
\\\begin{equation} p\_{\text{con}\|\text{un}}(y_i^{\text{con}} \mid
y_i^{\text{un}}) = \begin{cases} 1 & \text{ if } \| y_i^{\text{con}} -
y_i^{\text{un}} \| = 0 \\ \frac{2}{3} & \text{ if } \|
y_i^{\text{con}} - y_i^{\text{un}} \| = 1 \\ \frac{1}{3} & \text{ if }
\| y_i^{\text{con}} - y_i^{\text{un}} \| = 2 \end{cases}
\end{equation}\\ and \\p\_{\text{un}}(\cdot)\\ is given in Table
[9.1](#tab:confid-pun).

| Model | \\p\_{\text{un}}(\cdot)\\ |
|----|----|
| Poisson with no measurement errors, \\\xi \> 0\\ | \\\text{NegBinom}\left(\cdot \mid \xi^{-1}, \[1 + \mu_i w_i \xi\]^{-1}\right)\\ |
| Poisson with no measurement errors, \\\xi = 0\\ | \\\text{Poisson}(\cdot \mid \mu_i w_i)\\ |
| Poisson with undercount in outcome, \\\xi \> 0\\ | \\\text{NegBinom}\left(\cdot \mid \xi^{-1}, \[1 + \pi\_{g\[i\]} \mu_i w_i \xi\]^{-1}\right)\\ |
| Poisson with undercount in outcome, \\\xi = 0\\ | \\\text{Poisson}(\cdot \mid \pi\_{g\[i\]} \mu_i w_i)\\ |
| Poisson with overcount in outcome, \\\xi \> 0\\ | \\\text{NegBinom}\left(\cdot \mid \xi^{-1}, \[1 + (1 + \kappa\_{g\[i\]}) \mu_i w_i \xi\]^{-1}\right)\\ |
| Poisson with overcount in outcome, \\\xi = 0\\ | \\\text{Poisson}(\cdot \mid (1 + \kappa\_{g\[i\]}) \mu_i w_i)\\ |
| Poisson with miscount in outcome, \\\xi \> 0\\ | \\\text{NegBinom}\left(\cdot \mid \xi^{-1}, \[1 + (\pi\_{g\[i\]} + \kappa\_{h\[i\]}) \mu_i w_i \xi\]^{-1}\right)\\ |
| Poisson with miscount in outcome, \\\xi = 0\\ | \\\text{Poisson}(\cdot \mid (\pi\_{g\[i\]} + \kappa\_{h\[i\]}) \mu_i w_i)\\ |
| Poisson with noise added to outcome | \\\text{Skellam}\left(\cdot \mid \mu_i w_i + m\_{g\[i\]}, m\_{g\[i\]} \right)\\ |
| Poisson with measurement error in exposure | \\\text{NegBinom}\left(\cdot \mid 3 + d\_{g\[i\]}^{-1}, \[1 + (1 + d\_{g\[i\]}^{-1})^{-1} \mu_i w_i^{\text{obs}}\]^{-1} \right)\\ |
| Binomial with no measurement error, \\\xi \> 0\\ | \\\text{BetaBinomial}(\cdot \mid w_i, \xi^{-1} \mu_i, \xi^{-1} \[1-\mu_i\])\\ |
| Binomial with no measurement error, \\\xi = 0\\ | \\\text{Binomial}(\cdot \mid w_i, \mu_i)\\ |
| Binomial with measurement error in outcome | \\\text{Binomial}(\cdot \mid w_i, \pi\_{g\[i\]} \mu_i)\\ |

Table 9.1: Distribution \\p\_{\text{un}}(\cdot)\\ of the
unconfidentialized count. {.table}

#### 9.1.3 Deriving \\y_i^{\text{un}}\\

Draw from \\\begin{equation} p\_{\text{un}\|\text{con}}(y_i^{\text{un}}
\mid y_i^{\text{con}}) \propto
p\_{\text{con}\|\text{un}}(y_i^{\text{con}} \mid y_i^{\text{un}})
p\_{\text{un}}(y_i^{\text{un}}) \end{equation}\\ where
\\p\_{\text{con}\|\text{un}}(\cdot)\\ and \\p\_{\text{un}}(\cdot)\\ are
defined as in Section [9.1.2](#sec:confid-tmb).

## 10 Estimation

### 10.1 Filtering

TMB receives one row for each processed cell of Section
[2.2](#sec:data-proc). In a Poisson or binomial model, the outcome and
the exposure or size are the values for that cell. In a normal model,
the outcome and weight are the standardized values \\(y_i - \bar{y})/s\\
and \\w_i/\bar{w}\\ defined in Section [3.3](#sec:norm). Covariate
columns are the standardized columns of Section [6](#sec:pr-cov).

### 10.2 Inner-Outer Approximation

The inner-outer approximation cannot be used with models that include
data models. Estimation uses up to four steps. Steps 1 and 2 are always
carried out. Step 3 is carried out when the model has covariates, and
Step 4 when it has a dispersion term.

#### 10.2.1 Inner and outer variables

Select the variables to be used in the inner model. By default, these
are whichever of the age, sex, and time variables are present in the
model. When fewer than three of these variables are present, the fit
reports the variables it is using. When none of them are present, the
fit stops. The fit also stops when the selected variables form no term,
or when they form every term. All remaining variables are ‘outer’
variables. Any covariates specified through
[`set_covariates()`](https://bayesiandemography.github.io/bage/reference/set_covariates.md)
are also treated as ‘outer’ variables.

#### 10.2.2 Step 1: Fit inner model

In Poisson and binomial models we set dispersion \\\xi\\ to 0.

We aggregate the data using the classification formed by the inner
variables. A model with a confidentialization procedure is not
aggregated. The Poisson and binomial inner models have dispersion set to
0, so a model that is not aggregated in Section [2.2](#sec:data-proc)
because its dispersion is positive is aggregated in this step. In a
Poisson or binomial model, the outcome and the exposure or size are
combined as in that section; the formulas are repeated here for this
grouping. In a normal model, the outcome and the weight are standardized
with the constants of the original model, from Section [3.3](#sec:norm),
and the standardized values are then aggregated, even though a normal
model is not aggregated in Section [2.2](#sec:data-proc): the dispersion
estimated by the inner model is not used. We identify any rows in the
data where there are duplicated combinations of the inner variables. For
instance, if the inner variables are `age` and `sex`, and we have two
rows where `age` is `"20-24"` and sex is `"Female"`, then these rows
would count as duplicated combinations. We aggregate offset and outcome
variables across these duplicates. Let \\D\\ be the number of times a
particular combination is duplicated.

With Poisson models, the aggregation formula for outcomes is
\\\begin{equation} y^{\text{new}} = \sum\_{i=1}^D y_i^{\text{old}},
\end{equation}\\ and the aggregation formula for exposure is
\\\begin{equation} w^{\text{new}} = \begin{cases} 1 & \text{if }
w_i^{\text{old}} \equiv 1 \\ \sum\_{i=1}^D w_i^{\text{old}} &
\text{otherwise}. \end{cases} \end{equation}\\

With binomial models, the aggregation formula for outcomes is
\\\begin{equation} y^{\text{new}} = \sum\_{i=1}^D y_i^{\text{old}},
\end{equation}\\ and the aggregation formula for size is
\\\begin{equation} w^{\text{new}} = \sum\_{i=1}^D w_i^{\text{old}}.
\end{equation}\\

With normal models, on each original row set \\\begin{equation}
y_i^{\text{std}} = \frac{y_i - \bar{y}}{s}, \qquad w_i^{\text{std}} =
\frac{w_i}{\bar{w}}. \end{equation}\\ The aggregation formula for the
standardized outcome is the weighted mean \\\begin{equation}
y^{\text{new}} = \frac{\sum\_{i=1}^D w_i^{\text{std}}
y_i^{\text{std}}}{\sum\_{i=1}^D w_i^{\text{std}}}, \end{equation}\\ and
the aggregation formula for the standardized weight is
\\\begin{equation} w^{\text{new}} = \sum\_{i=1}^D w_i^{\text{std}}.
\end{equation}\\

We remove all terms not involving ‘inner’ variables, other than the
intercept term, from the model. We fit the resulting model.

#### 10.2.3 Step 2: Fit outer model

Let \\\hat{\mu}\_i^{\text{in}}\\ be the fitted value of \\\mu_i\\ from
the inner model. In a Poisson or binomial model,
\\\hat{\mu}\_i^{\text{in}}\\ is the inverse link of the inner linear
predictor. In a normal model, the linear predictor equals \\\mu_i\\ on
the standardized scale of Section [3.3](#sec:norm).

**Poisson model**

On each original row, set the exposure to \\w_i^{\text{out}} =
\hat{\mu}\_i^{\text{in}} w_i\\. When no exposure was supplied, \\w_i
\equiv 1\\. Remove all terms involving the ‘inner’ variables, plus the
intercept, from the model. Unless the model includes a
confidentialization procedure, aggregate using the classification formed
by the outer variables and any covariates, summing the outcome and
summing these adjusted exposures. Set dispersion to 0. Fit the model.

**Binomial model**

Set dispersion to 0. Use Known priors for the ‘inner’ terms, based on
point estimates from the inner model, and otherwise keep the original
model. Rows that share every classifying variable and every covariate
are aggregated unless the model includes a confidentialization
procedure. Fit the model.

**Normal model**

Standardize the outcome and the weight using the constants of Section
[3.3](#sec:norm). On each original row, set \\\begin{equation}
y_i^{\text{out}} = \frac{y_i - \bar{y}}{s} - \hat{\mu}\_i^{\text{in}}
\end{equation}\\ and \\w_i^{\text{out}} = w_i/\bar{w}\\. Remove all
terms involving the ‘inner’ variables, plus the intercept, from the
model. The data are not aggregated. The original dispersion term is
retained. Fit the model.

#### 10.2.4 Step 3: Re-estimate the intercept and covariate coefficients

This step is carried out when the model has covariates. Re-estimate the
intercept and the covariate coefficients, holding the other parameters
at their point estimates from Steps 1 and 2. In a Poisson or binomial
model, dispersion is held at 0. In a normal model, dispersion is held at
its point estimate from Step 2. The covariates are standardized on the
processed cells of the original model.

#### 10.2.5 Step 4: Calculate dispersion

If the original model includes a dispersion term, then estimate
dispersion. Let \\\hat{\mu}\_i^{\text{comb}}\\ be the value of \\\mu_i\\
formed from the point estimates of the inner and outer terms. When Step
3 was carried out, the intercept and the covariate coefficients in this
value are the Step 3 estimates. In a Poisson model
\\\hat{\mu}\_i^{\text{comb}}\\ is the exponential of the combined linear
predictor. In a normal model it is the combined linear predictor on the
standardized scale of Section [3.3](#sec:norm).

**Poisson model**

Use the original disaggregated data, or, if the original data contains
more than 10,000 rows, select 10,000 rows at random from the original
data. Remove all terms from the original model except for the intercept.
On each row, set the exposure to \\w_i^{\text{out}} =
\hat{\mu}\_i^{\text{comb}} w_i\\. When no exposure was supplied, \\w_i
\equiv 1\\.

**Binomial model**

Use the original disaggregated data, or, if the original data contains
more than 10,000 rows, select 10,000 rows at random from the original
data. Fit the original model, but with all terms except the intercept
having Known priors, where the values are the point estimates from Steps
1 and 2. Covariate coefficients are held at their Step 3 point
estimates.

**Normal model**

Use the original disaggregated data, or, if the original data contains
more than 10,000 rows, select 10,000 rows at random from the original
data. Remove all terms from the original model except for the intercept.
On each row, using the constants of Section [3.3](#sec:norm), set
\\\begin{equation} y_i^{\text{out}} = \frac{y_i - \bar{y}}{s} -
\hat{\mu}\_i^{\text{comb}} \end{equation}\\ and \\w_i^{\text{out}} =
w_i/\bar{w}\\.

Posterior distributions for the inner terms are taken from the inner
model, including the intercept when the model has no covariates. When
the model has covariates, the posterior distribution for the intercept
is taken from Step 1, shifted so that its point estimate equals the Step
3 estimate, and the posterior distributions for the covariate
coefficients are taken from Step 3. Shifting, rather than replacing, the
intercept keeps its correlation with the inner terms. Posterior
distributions for the outer terms are taken from the outer model. When
the original model includes a dispersion term, its posterior
distribution is taken from Step 4.

## 11 Deriving outputs

Running TMB yields a mean vector \\\pmb{m}\\ and a precision matrix
\\\pmb{Q}\\. These define an approximate normal posterior for the
working parameters:

- the free parameters in the intercept, main effects, and interactions
  \\\pmb{\beta}^{(m)}\\, \\m = 0, \cdots, M\\,
- hyperparameters for the \\\pmb{\beta}^{(m)}\\, in many cases on a
  transformed scale, such as a log scale,
- hyperparameters that are treated as random effects,
- \\\log\xi\\, when the model has a dispersion term,
- the covariate coefficient vector \\\pmb{\zeta}\\, when the model has
  covariates, and
- data-model parameters, when the model has a data model.

Let \\\tilde{\pmb{\theta}}\\ denote a vector containing these
quantities. We draw \\\tilde{\pmb{\theta}} \mid \pmb{m}, \pmb{Q}\\ from
the normal distribution with mean \\\pmb{m}\\ and precision \\\pmb{Q}\\,
typically using sparse matrix methods (as implemented in package
**sparseMVN**). Entries that are held fixed are set to those fixed
values.

Transformed hyperparameters are then converted back to their original
units, and \\\log\xi\\ is exponentiated to give \\\xi\\. Data-model
parameters are converted to the scale on which they are reported. The
reported effects \\\pmb{\beta}^{(m)}\\ are obtained from the free
parameters by the same linear map used in estimation. That map inserts
the values required by the constraints and by Known priors. The
resulting values are denoted \\\pmb{\theta}\\.

In a Poisson or binomial model with a dispersion term, the fitted value
is a draw from \\\gamma_i \mid y_i, \pmb{\theta}\\, using the
conditional distributions in Sections [3.1](#sec:pois) and
[3.2](#sec:binom). When the model has no dispersion term, the fitted
value is \\\mu_i\\. Where the outcome has been confidentialized, or a
data model applies to the outcome or the exposure, the value used in
this calculation is a draw of the true outcome or exposure.

In a normal model the fitted value is \\\gamma_i = \bar{y} + s\mu_i\\,
with \\\mu_i\\ and \\\xi\\ on the standardized scale of Section
[3.3](#sec:norm). The stored draws, and the default results from
[`components()`](https://generics.r-lib.org/reference/components.html)
and
[`dispersion()`](https://bayesiandemography.github.io/bage/reference/dispersion.md),
remain on that scale. Setting `original_scale = TRUE` converts the
intercept to \\\bar{y} + s\\ times its standardized value, multiplies
the effect, trend, season, and error components by \\s\\, and converts
dispersion to \\s\sqrt{\bar{w}}\\\xi\\. Hyperparameters and covariate
coefficients remain on the standardized scale. Fitted values from
[`augment()`](https://generics.r-lib.org/reference/augment.html) are
always \\\bar{y} + s\mu_i\\.

## 12 Simulation

These steps generate one draw from the prior. This is what
[`augment()`](https://generics.r-lib.org/reference/augment.html) returns
for an unfitted model. The inputs are the exposure, size, or weights
\\\pmb{w}\\ (Section [2.1](#sec:data-raw)) and, when the model has
covariates, the covariate matrix \\\pmb{Z}\\.

1.  Draw the hyperparameters for every term \\\pmb{\beta}^{(m)}\\, \\m =
    0, \cdots, M\\. An
    [`NFix()`](https://bayesiandemography.github.io/bage/reference/NFix.md)
    prior has no hyperparameter. This is the usual prior for the
    intercept.
2.  Conditional on those hyperparameters, draw any random-effect
    hyperparameters, spline terms, and SVD terms, and then draw the
    effects \\\pmb{\beta}^{(m)}\\. A Known prior keeps its supplied
    values. For a seasonal term, the effect is the sum of the trend and
    the seasonal effect. The seasonal effect uses the initial seasonal
    standard deviation and, where the seasonal pattern evolves, the
    innovation standard deviation defined for that prior.
3.  When the model has covariates, draw \\\zeta_p \sim \text{N}(0, 1)\\
    independently for each column of \\\pmb{Z}\\.
4.  When the model has a dispersion term, draw \\\xi\\ from its
    exponential prior. When a data model has parameters, draw those
    parameters from their priors.
5.  Form the linear predictor \\\sum\_{m=0}^{M} \pmb{X}^{(m)}
    \pmb{\beta}^{(m)} + \pmb{Z}\pmb{\zeta}\\. The seasonal, spline, and
    SVD contributions are already included in \\\pmb{\beta}^{(m)}\\.
6.  Apply the inverse link to obtain \\\pmb{\mu}\\: the exponential for
    a Poisson model, the inverse logit for a binomial model, and the
    identity for a normal model.
7.  In a Poisson or binomial model with a dispersion term, draw
    \\\gamma_i\\ from its prior given \\\mu_i\\ and \\\xi\\, using the
    gamma distribution of Section [3.1](#sec:pois) or the beta
    distribution of Section [3.2](#sec:binom). With no dispersion term,
    the fitted value is \\\mu_i\\.
8.  Draw the outcome from that fitted value. In a Poisson model, \\y_i
    \sim \text{Poisson}(\gamma_i w_i)\\. In a binomial model, \\y_i \sim
    \text{Binomial}(w_i, \gamma_i)\\. In both cases \\\gamma_i\\ denotes
    the fitted value from Step 7, so \\\gamma_i = \mu_i\\ when the model
    has no dispersion term. In a normal model, \\\begin{equation} y_i
    \sim \text{N}\left(\bar{y} + s\mu_i,\\ \frac{\bar{w}\\ s^2
    \xi^2}{w_i}\right), \end{equation}\\ using the constants
    \\\bar{y}\\, \\s\\, and \\\bar{w}\\ from the outcome and weights
    already stored in the model (Section [3.3](#sec:norm)).
9.  When a data model is present, draw the observed outcome or exposure
    from this true value. Confidentialization is then applied to the
    observed outcome. The outcome or exposure column holds the observed
    or confidentialized value, and the true value is retained beside it.

## 13 Replicate data

[`replicate_data()`](https://bayesiandemography.github.io/bage/reference/replicate_data.md)
draws from the posterior distribution of a fitted model. The default
number of replicate datasets is 19. For a Poisson or binomial model,
`condition_on = "fitted"` uses the posterior draws of \\\gamma_i\\.
`condition_on = "expected"` draws a new \\\gamma_i^{\text{rep}}\\ from
its prior given the posterior draws of \\\mu_i\\ and \\\xi\\. The
default is `"expected"` when the model has a dispersion term, and
`"fitted"` otherwise. `"expected"` requires a dispersion term. With no
dispersion term, \\\gamma_i = \mu_i\\.

### 13.1 Model

#### 13.1.1 Poisson likelihood

##### 13.1.1.1 Condition on \\\pmb{\gamma}\\

\\\begin{equation} y_i^{\text{rep}} \sim \text{Poisson}(\gamma_i w_i)
\end{equation}\\

##### 13.1.1.2 Condition on \\(\pmb{\mu}, \xi)\\

\\\begin{align} y_i^{\text{rep}} & \sim
\text{Poisson}(\gamma_i^{\text{rep}} w_i) \\ \gamma_i^{\text{rep}} &
\sim \text{Gamma}(\xi^{-1}, (\xi \mu_i)^{-1}) \end{align}\\ which is
equivalent to \\\begin{equation} y_i^{\text{rep}} \sim
\text{NegBinom}\left(\xi^{-1}, (1 + \mu_i w_i \xi)^{-1}\right)
\end{equation}\\

#### 13.1.2 Binomial likelihood

##### 13.1.2.1 Condition on \\\pmb{\gamma}\\

\\\begin{equation} y_i^{\text{rep}} \sim \text{Binomial}(w_i, \gamma_i)
\end{equation}\\

##### 13.1.2.2 Condition on \\(\pmb{\mu}, \xi)\\

\\\begin{align} y_i^{\text{rep}} & \sim \text{Binomial}(w_i,
\gamma_i^{\text{rep}}) \\ \gamma_i^{\text{rep}} & \sim
\text{Beta}\left(\xi^{-1} \mu_i, \xi^{-1}(1 - \mu_i)\right)
\end{align}\\

#### 13.1.3 Normal likelihood

A normal model uses one replicate distribution, and a supplied value for
`condition_on` is unused. The outcome is drawn on the original scale of
Section [3.3](#sec:norm), \\\begin{equation} y_i^{\text{rep}} \sim
\text{N}\left(\bar{y} + s\mu_i,\\ \frac{\bar{w}\\ s^2
\xi^2}{w_i}\right). \end{equation}\\

#### 13.1.4 Data models and confidentialization

If the model includes a data model for the outcome, the observed outcome
is drawn from the true replicate outcome. Confidentialization is then
applied to that observed outcome. An exposure data model is available
for a Poisson model and requires dispersion 0. The replicate outcome is
drawn using a posterior draw of the true exposure, and the exposure
column in the returned data remains the original observed exposure.

### 13.2 Code

    replicate_data(x, condition_on = NULL, n = 19)

- `condition_on` is `"fitted"` or `"expected"`. `NULL` uses `"expected"`
  when the model has a dispersion term and `"fitted"` otherwise.
- `n` is the number of replicate datasets.

## 14 Appendices

### 14.1 Definitions

The table lists the symbols used in the model. A symbol with two roles
has one row for each role. Appendix [14.2](#app:svd) defines
\\\pmb{A}\\, \\\pmb{U}\\, \\\pmb{D}\\, and \\\pmb{V}\\ for the
construction of an SVD prior.

| Quantity | Definition |
|:---|:---|
| \\i\\ | Index for a processed cell. \\i = 1, \cdots, n\\. |
| \\n\\ | Number of processed cells (Section [2.2](#sec:data-proc)). |
| \\D\\ | Number of raw rows combined into one processed cell. |
| \\y_i\\ | Outcome in cell \\i\\. |
| \\w_i\\ | Exposure, number of trials, or weight in cell \\i\\. |
| \\y_i^{\text{true}}\\ | Outcome in the system model when the outcome has a data model. |
| \\y_i^{\text{obs}}\\ | Outcome produced by an outcome data model. |
| \\y_i^{\text{un}}\\ | Count before confidentialization. |
| \\y_i^{\text{con}}\\ | Count after confidentialization. |
| \\w_i^{\text{true}}\\ | Exposure in the system model when the exposure has a data model. |
| \\w_i^{\text{obs}}\\ | Exposure produced by an exposure data model. |
| \\\gamma_i\\ | Rate in the Poisson model, probability in the binomial model, and mean of \\y_i\\ in the normal model. With dispersion, the Poisson rate and the binomial probability are drawn around \\\mu_i\\. |
| \\\mu_i\\ | Mean rate in the Poisson model and mean probability in the binomial model. With dispersion, the mean of \\\gamma_i\\. In the normal model, the linear predictor on the standardized scale, so the mean of \\y_i\\ is \\\gamma_i = \bar{y} + s \mu_i\\. |
| \\\xi\\ | Dispersion. In a Poisson or binomial model, \\\xi = 0\\ removes the gamma or beta layer. In the normal model, the standard deviation on the standardized scale. |
| \\\mu\_{\xi}\\ | Mean of the exponential prior for \\\xi\\. The value 0 fixes \\\xi\\ at 0 in a Poisson or binomial model. |
| \\\sigma^2\\ | Variance factor in the normal model. \\\sigma^2 = \bar{w} s^2 \xi^2\\, and the variance of \\y_i\\ is \\w_i^{-1} \sigma^2\\. |
| \\\bar{y}\\ | Mean of the outcome over the \\n\\ processed cells. A normal noise data model calculates it from \\y_i^{\text{obs}}\\. |
| \\s\\ | Standard deviation of the outcome over the \\n\\ processed cells. A normal noise data model calculates it from \\y_i^{\text{obs}}\\. |
| \\\bar{w}\\ | Mean of the weights over the \\n\\ processed cells. |
| \\g()\\ | Link function in equation [(4.1)](#eq:means). Log for a Poisson model, logit for a binomial model, and the identity for a normal model. |
| \\m\\ | Index for a term. \\m = 0\\ is the intercept and \\m = 1, \cdots, M\\ are main effects and interactions. |
| \\\beta^{(0)}\\ | Intercept. |
| \\\pmb{\beta}^{(m)}\\ | Main effect or interaction, a vector of length \\J_m\\. |
| \\j\\ | Index for an element of \\\pmb{\beta}^{(m)}\\. \\j = 1, \cdots, J_m\\. |
| \\\beta_j^{(m)}\\ | Element \\j\\ of \\\pmb{\beta}^{(m)}\\. |
| \\j_i^m\\ | Element of \\\pmb{\beta}^{(m)}\\ used in cell \\i\\. |
| \\J_m\\ | Number of elements of \\\pmb{\beta}^{(m)}\\. For a term indexed by \\u\\ and \\v\\, \\J_m = U_m V_m\\. `"by"` constraints leave \\J_m\\ unchanged and use \\L_m\\ in place of \\U_m\\ for the free parameters. |
| \\\pmb{X}^{(m)}\\ | \\n \times J_m\\ matrix of 0s and 1s. Row \\i\\ selects the element of \\\pmb{\beta}^{(m)}\\ in \\g(\mu_i)\\. |
| \\\pmb{Z}\\ | \\n \times P\\ matrix of covariate values, with no intercept column. |
| \\P\\ | Number of covariate coefficients. |
| \\\pmb{\zeta}\\ | Covariate coefficients. \\\zeta_p \sim \text{N}(0, 1)\\ for \\p = 1, \cdots, P\\. |
| \\x_i\\ | Numeric covariate in cell \\i\\. |
| \\\bar{x}\\, \\s_x\\ | Mean and standard deviation of a numeric covariate in the \\n\\ processed cells. |
| \\z_i\\ | Standardized numeric covariate, \\(x_i - \bar{x}) / s_x\\. A transformation in the covariate formula is applied to this value. |
| \\C\\ | Number of levels of a categorical covariate. The covariate contributes \\C - 1\\ columns of \\\pmb{Z}\\. |
| \\u\\ | Index for a combination of the ‘by’ variables. \\u = 1, \cdots, U_m\\. |
| \\U_m\\ | Number of combinations of the ‘by’ variables. \\U_m = \prod_k d_k\\, and \\U_m = 1\\ when the term has no ‘by’ variable. |
| \\d_k\\ | Number of elements in the \\k\\th ‘by’ variable. |
| \\v\\ | Index for a position in the ‘along’ dimension. \\v = 1, \cdots, V_m\\. |
| \\V_m\\ | Number of positions in the ‘along’ dimension. In an SVD prior, the length of the age profile. |
| \\L_m\\ | Number of unrestricted combinations of the ‘by’ variables when `con` is `"by"`. \\L_m = \prod_k (d_k - 1)\\ (Section [5.1.2](#sec:constraints)). |
| \\h\\ | Forecast step. \\h = 1, \cdots, H\\. |
| \\H\\ | Number of periods being forecast. |
| \\A_0^{(m)}\\ | Standard deviation of the fixed normal prior in [`NFix()`](https://bayesiandemography.github.io/bage/reference/NFix.md), and of the initial value in a random-walk prior. The value 0 fixes that initial value at 0. |
| \\\tau_m\\ | Standard deviation of an [`N()`](https://bayesiandemography.github.io/bage/reference/N.md) effect or of the innovations in a random-walk prior. In [`AR()`](https://bayesiandemography.github.io/bage/reference/AR.md) and [`Lin_AR()`](https://bayesiandemography.github.io/bage/reference/Lin_AR.md) it is the marginal standard deviation of the AR component, and in [`AR1()`](https://bayesiandemography.github.io/bage/reference/AR1.md) and [`Lin_AR1()`](https://bayesiandemography.github.io/bage/reference/Lin_AR1.md) the marginal standard deviation of the AR1 component. When `df` is supplied, it is the scale of the t distribution for the random-walk innovations. |
| \\A\_{\tau}^{(m)}\\ | Scale of the half-normal prior for \\\tau_m\\. |
| \\\tilde{\tau}\_m\\ | Marginal standard deviation of the AR errors in [`RW2_AR()`](https://bayesiandemography.github.io/bage/reference/RW2_AR.md) and [`RW2_AR1()`](https://bayesiandemography.github.io/bage/reference/RW2_AR1.md). |
| \\A\_{\tilde{\tau}}^{(m)}\\ | Scale of the half-normal prior for \\\tilde{\tau}\_m\\. |
| \\\nu_m\\ | Degrees of freedom of the t distribution for random-walk innovations when `df` is supplied. |
| \\\eta_u^{(m)}\\ | Slope for ‘by’ combination \\u\\ in [`Lin()`](https://bayesiandemography.github.io/bage/reference/Lin.md), [`Lin_AR()`](https://bayesiandemography.github.io/bage/reference/Lin_AR.md), and [`Lin_AR1()`](https://bayesiandemography.github.io/bage/reference/Lin_AR1.md). \\\eta_u^{(m)} \sim \text{N}\left(B\_{\eta}^{(m)}, (A\_{\eta}^{(m)})^2\right)\\. |
| \\B\_{\eta}^{(m)}\\ | Mean of the slope \\\eta_u^{(m)}\\. |
| \\A\_{\eta}^{(m)}\\ | Standard deviation of the slope in a `Lin` prior, and the standard deviation used for the second value of a second-order random walk. |
| \\\epsilon\_{u,v}^{(m)}\\ | Error around the systematic component \\\alpha\_{u,v}^{(m)}\\ in [`Lin()`](https://bayesiandemography.github.io/bage/reference/Lin.md), [`Lin_AR()`](https://bayesiandemography.github.io/bage/reference/Lin_AR.md), [`Lin_AR1()`](https://bayesiandemography.github.io/bage/reference/Lin_AR1.md), [`RW2_AR()`](https://bayesiandemography.github.io/bage/reference/RW2_AR.md), and [`RW2_AR1()`](https://bayesiandemography.github.io/bage/reference/RW2_AR1.md). |
| \\\omega_m\\ | Innovation standard deviation. In [`AR()`](https://bayesiandemography.github.io/bage/reference/AR.md) and [`Lin_AR()`](https://bayesiandemography.github.io/bage/reference/Lin_AR.md), \\\omega_m^2 = \tau_m^2 \prod\_{k=1}^{K_m}\left(1 - (r_k^{(m)})^2\right)\\. In [`RW2_AR()`](https://bayesiandemography.github.io/bage/reference/RW2_AR.md) the same relation uses \\\tilde{\tau}\_m\\ in place of \\\tau_m\\. In [`RW_Seas()`](https://bayesiandemography.github.io/bage/reference/RW_Seas.md) and [`RW2_Seas()`](https://bayesiandemography.github.io/bage/reference/RW2_Seas.md), the innovation standard deviation of the seasonal effect. |
| \\A\_{\omega}^{(m)}\\ | Scale of the half-normal prior for the seasonal innovation standard deviation \\\omega_m\\. The value 0 holds the seasonal pattern fixed over time. |
| \\\phi_m\\ | Autocorrelation in an AR1 component. \\\phi_m = a\_{0,m} + (a\_{1,m} - a\_{0,m}) \phi_m^{\prime}\\, with \\\phi_m^{\prime} \sim \text{Beta}(S_1^{(m)}, S_2^{(m)})\\. |
| \\\phi_k^{(m)}\\ | Coefficient of lag \\k\\ in an AR prior of order \\K_m\\, obtained from the partial autocorrelations by the Durbin-Levinson recursion. |
| \\r_k^{(m)}\\ | Partial autocorrelation at lag \\k\\. \\(r_k^{(m)} + 1) / 2 \sim \text{Beta}(S_1^{(m)}, S_2^{(m)})\\. |
| \\a\_{0,m}\\, \\a\_{1,m}\\ | Lower and upper bounds for \\\phi_m\\, with \\-1 \le a\_{0,m} \< a\_{1,m} \le 1\\. The coefficient lies strictly between these bounds. |
| \\S_1^{(m)}\\, \\S_2^{(m)}\\ | Shape parameters of the beta prior for \\\phi_m^{\prime}\\ or for \\(r_k^{(m)} + 1) / 2\\. |
| \\S_m\\ | Length of the seasonal period in [`RW_Seas()`](https://bayesiandemography.github.io/bage/reference/RW_Seas.md) and [`RW2_Seas()`](https://bayesiandemography.github.io/bage/reference/RW2_Seas.md). |
| \\\lambda\_{u,v}^{(m)}\\ | Seasonal effect in [`RW_Seas()`](https://bayesiandemography.github.io/bage/reference/RW_Seas.md) and [`RW2_Seas()`](https://bayesiandemography.github.io/bage/reference/RW2_Seas.md). \\\beta\_{u,v}^{(m)} = \alpha\_{u,v}^{(m)} + \lambda\_{u,v}^{(m)}\\. |
| \\A\_{\lambda}^{(m)}\\ | Standard deviation of the initial seasonal values \\\lambda\_{u,v}^{(m)}\\, \\v = 1, \cdots, S_m - 1\\. |
| \\\alpha\_{u,v}^{(m)}\\ | Systematic component of \\\beta\_{u,v}^{(m)}\\ in [`Lin()`](https://bayesiandemography.github.io/bage/reference/Lin.md), [`Lin_AR()`](https://bayesiandemography.github.io/bage/reference/Lin_AR.md), [`Lin_AR1()`](https://bayesiandemography.github.io/bage/reference/Lin_AR1.md), [`RW2_AR()`](https://bayesiandemography.github.io/bage/reference/RW2_AR.md), [`RW2_AR1()`](https://bayesiandemography.github.io/bage/reference/RW2_AR1.md), [`RW_Seas()`](https://bayesiandemography.github.io/bage/reference/RW_Seas.md), and [`RW2_Seas()`](https://bayesiandemography.github.io/bage/reference/RW2_Seas.md). In the `Lin` priors it is a straight line through \\\eta_u^{(m)}\\. In the others it is a random walk. |
| \\\pmb{\alpha}\_u^{(m)}\\ | Coefficient vector in [`Sp()`](https://bayesiandemography.github.io/bage/reference/Sp.md) and the SVD priors. \\\pmb{\beta}\_u^{(m)} = \pmb{B}^{(m)} \pmb{\alpha}\_u^{(m)}\\ in [`Sp()`](https://bayesiandemography.github.io/bage/reference/Sp.md), and \\\pmb{\beta}\_u^{(m)} = \pmb{F}^{(m)} \pmb{\alpha}\_u^{(m)} + \pmb{g}^{(m)}\\ in an SVD prior. The independent and dynamic SVD models use \\\alpha\_{s,u,k}^{(m)}\\ and \\\alpha\_{u,k,t}^{(m)}\\. |
| \\K_m\\ | Length of \\\pmb{\alpha}\_u^{(m)}\\. The number of B-splines in [`Sp()`](https://bayesiandemography.github.io/bage/reference/Sp.md), the number of SVD components, and the order of an AR prior. |
| \\\pmb{B}^{(m)}\\ | \\V_m \times K_m\\ matrix of centered B-splines in [`Sp()`](https://bayesiandemography.github.io/bage/reference/Sp.md). |
| \\\pmb{b}\_k^{(m)}\\ | Column \\k\\ of \\\pmb{B}^{(m)}\\, evaluated at \\\pmb{v} = (1, \cdots, V_m)^{\top}\\. |
| \\\pmb{F}^{(m)}\\ | \\V_m \times K_m\\ matrix of SVD components. In the independent model, \\\pmb{F}\_s^{(m)}\\ is the matrix for sex or gender \\s\\. Constructed in Appendix [14.2](#app:svd). |
| \\\pmb{g}^{(m)}\\ | Offset in an SVD prior for the \\K_m\\ components in use, a vector of length \\V_m\\. In the independent model, \\\pmb{g}\_s^{(m)}\\ is the offset for sex or gender \\s\\. Constructed in Appendix [14.2](#app:svd). |
| \\s\\, \\S\\ | Sex or gender in the independent SVD model, and the number of sexes or genders. \\s = 1, \cdots, S\\. |
| \\t\\ | Time index in a dynamic SVD prior. \\t = 1, \cdots, T\\. |
| \\T\\ | Length of the time dimension in a dynamic SVD prior. |
| \\g\\ | Group in a data-model prior. Cell \\i\\ belongs to group \\g\[i\]\\. |
| \\h\\ | Group in the prior for a miscount overcount rate. Cell \\i\\ belongs to group \\h\[i\]\\. |
| \\z_g\\ | N(0, 1) latent variable for a data-model parameter in group \\g\\. The miscount model uses \\z_g^{(\pi)}\\ and \\z_h^{(\kappa)}\\. |
| \\u_g\\ | Probability integral transform \\F\_{\text{N}(0,1)}(z_g)\\. The data-model parameter is the corresponding quantile of its prior. |
| \\\pi_g\\ | Inclusion probability in an undercount or miscount data model. A true event in group \\g\\ is recorded with probability \\\pi_g\\. |
| \\\kappa_g\\, \\\kappa_h\\ | Overcount rate. Spurious events have mean \\\kappa_g \gamma_i w_i\\, or \\\kappa_h \gamma_i w_i\\ in the miscount model. |
| \\m_g\\, \\d_g\\ | Mean and dispersion supplied for a beta or gamma data-model prior for group \\g\\. In the miscount model the pairs are \\m_g^{(\pi)}\\, \\d_g^{(\pi)}\\ and \\m_h^{(\kappa)}\\, \\d_h^{(\kappa)}\\. In the exposure data model, \\d_g = c_g^2\\. In the Poisson noise model, \\m_g = s_g^2 / 2\\ is the Skellam parameter. |
| \\s_g\\ | Standard deviation of additive measurement error in group \\g\\, supplied by the user. |
| \\c_g\\ | Coefficient of variation of observed exposure in group \\g\\. |
| \\u_i\\ | Number of true events included in the observed count, in the miscount data model. \\y_i^{\text{obs}} = u_i + v_i\\. |
| \\v_i\\ | Number of spurious events in the observed count, in the miscount data model. |
| \\x_i\\ | Difference \\y_i^{\text{true}} - y_i^{\text{obs}}\\ used to draw the true outcome in an undercount data model. |
| \\\epsilon_i\\ | Measurement error added to the outcome in an overcount or noise data model. |
| \\\tau_1\\, \\\tau_2\\ | Precisions of the true outcome and of the measurement error in the normal noise data model. \\\tau_1 = w_i / \sigma^2\\ and \\\tau_2 = 1 / s\_{g\[i\]}^2\\. |
| \\\lambda_i\\ | Weight on the data-model estimate in the conditional mean of \\w_i^{\text{true}}\\. |

### 14.2 SVD prior for age

Let \\\pmb{A}\\ be a matrix of age-specific estimates from an
international database. Each column of \\\pmb{A}\\ is one set of
estimates, such as mortality rates in Japan in 2010, or labour force
participation rates in Germany in 1980. Columns that contain a missing
value are removed. Before a log transform, a value that is not strictly
positive is replaced by the smallest strictly positive finite value in
the matrix that remains. Before a logit transform, a value outside \\(0,
1)\\ is replaced by the smallest or largest value inside that interval.
From this point, \\\pmb{A}\\ denotes the transformed matrix. Its entries
lie in \\(-\infty, \infty)\\.

Let \\\pmb{U}\\, \\\pmb{D}\\, and \\\pmb{V}\\ be the factors from a
singular value decomposition of \\\pmb{A}\\ in which the first \\K\\
components have been retained, so that \\\begin{equation} \pmb{A}
\approx \pmb{U} \pmb{D} \pmb{V}. \tag{14.1} \end{equation}\\ The \\k\\th
row of \\\pmb{V}\\ holds the coefficients of the \\k\\th component. Let
\\n\\ be the number of columns of \\\pmb{A}\\, and let \\m_k\\ and
\\s_k\\ be the mean and sample standard deviation of that row. The
sample standard deviation uses the divisor \\n - 1\\. Write \\\pmb{m} =
(m_1, \cdots, m_K)^{\top}\\ and \\\pmb{s} = (s_1, \cdots, s_K)^{\top}\\.

The prior uses the first \\r\\ components, where \\1 \le r \le K\\. Let
\\\pmb{U}\_r\\ be the first \\r\\ columns of \\\pmb{U}\\, \\\pmb{D}\_r\\
the leading \\r \times r\\ submatrix of \\\pmb{D}\\, \\\pmb{V}\_r\\ the
first \\r\\ rows of \\\pmb{V}\\, and \\\pmb{m}\_r\\ and \\\pmb{s}\_r\\
the first \\r\\ elements of \\\pmb{m}\\ and \\\pmb{s}\\. Define
\\\begin{equation} \tilde{\pmb{V}}\_r = (\text{diag}(\pmb{s}\_r))^{-1}
(\pmb{V}\_r - \pmb{m}\_r \pmb{1}^{\top}). \end{equation}\\ Each row of
\\\tilde{\pmb{V}}\_r\\ has sample mean 0 and sample standard
deviation 1. The rank-\\r\\ approximation is \\\begin{align} \pmb{A} &
\approx \pmb{U}\_r \pmb{D}\_r (\text{diag}(\pmb{s}\_r)
\tilde{\pmb{V}}\_r + \pmb{m}\_r \pmb{1}^{\top}) \\ & = \pmb{F}\_r
\tilde{\pmb{V}}\_r + \pmb{g}\_r \pmb{1}^{\top}, \tag{14.2} \end{align}\\
where \\\pmb{F}\_r = \pmb{U}\_r \pmb{D}\_r \text{diag}(\pmb{s}\_r)\\ and
\\\pmb{g}\_r = \pmb{U}\_r \pmb{D}\_r \pmb{m}\_r\\.

For a combined-sex or joint decomposition, the scaled SVD stores
\\\pmb{F}\_K\\ and the offsets \\\pmb{g}\_1, \ldots, \pmb{g}\_K\\. In
Section [5.19](#sec:pr-svd), \\r = K_m\\, the matrix \\\pmb{F}^{(m)}\\
is the first \\K_m\\ columns of \\\pmb{F}\_K\\, and the offset is
\\\pmb{g}^{(m)} = \pmb{g}\_{K_m}\\.

Let \\\tilde{\pmb{v}}\_l\\ be a column drawn uniformly from
\\\tilde{\pmb{V}}\_r\\. Then \\\text{E}\[\tilde{v}\_{kl}\] = 0\\ and
\\\text{var}\[\tilde{v}\_{kl}\] = (n - 1) / n\\. If \\\pmb{z}\\ is a
vector of \\r\\ standard normal variables, then \\\begin{equation}
\pmb{F}\_r \pmb{z} + \pmb{g}\_r \end{equation}\\ should look
approximately like a randomly-selected column from \\\pmb{A}\\. This
standard normal prior matches the sample standard deviation used to
construct \\\tilde{\pmb{V}}\_r\\.

When sexes or genders are modelled independently, this decomposition is
carried out separately for each sex or gender. The stored matrix is
block diagonal, with the female block first and the male block second.
Element \\r\\ of the stored offset concatenates the female
\\\pmb{g}\_r\\ and then the male \\\pmb{g}\_r\\. The prior uses the
first \\K_m\\ columns of each block, together with that concatenated
offset.

### 14.3 Derivation of quantities used in data models

#### 14.3.1 Derivation of \\y_i^{\text{true}} \mid y_i^{\text{obs}}, \pi\_{g\[i\]}, \mu_i, \xi, w_i\\

Derivation of formula from Section [8.2](#sec:datamod-pois-under)

When \\\xi \> 0\\, \\\begin{align} & p(y_i^{\text{true}} \mid
y_i^{\text{obs}}, \pi\_{g\[i\]}, \mu_i, w_i, \xi) \\ & \propto
p(y_i^{\text{obs}} \mid y_i^{\text{true}}, \pi\_{g\[i\]}, \mu_i, w_i,
\xi) p(y_i^{\text{true}} \mid \pi\_{g\[i\]}, \mu_i, w_i, \xi) \\ & =
\text{Binomial}(y_i^{\text{obs}} \mid y_i^{\text{true}}, \pi\_{g\[i\]})
\times \text{NegBinom}(y_i^{\text{true}} \mid \xi^{-1}, \[1 + \mu_i w_i
\xi\]^{-1}) \\ & = \frac{y_i^{\text{true}}!}{y_i^{\text{obs}}!
(y_i^{\text{true}} - y_i^{\text{obs}})!}
\pi\_{g\[i\]}^{y_i^{\text{obs}}}
(1-\pi\_{g\[i\]})^{y_i^{\text{true}}-y_i^{\text{obs}}} \\ & \quad \times
\frac{\Gamma(y_i^{\text{true}} + \xi^{-1})}{y_i^{\text{true}}!
\Gamma(\xi^{-1})} \left( \frac{1}{ 1 + \mu_i w_i \xi} \right)^{\xi^{-1}}
\left( \frac{\mu_i w_i \xi}{1 + \mu_i w_i\\ \xi}
\right)^{y_i^{\text{true}}} \\ & \propto
\frac{\Gamma(y_i^{\text{true}} + \xi^{-1})}{(y_i^{\text{true}} -
y_i^{\text{obs}})!} \left( \frac{ (1-\pi\_{g\[i\]}) \mu_i w_i \xi}{1 +
\mu_i w_i \xi} \right)^{y_i^{\text{true}}}, \end{align}\\ which is the
kernel for the distribution \\\begin{equation} \text{NegBinom}\left(
y_i^{\text{true}} - y_i^{\text{obs}} \\\middle\|\\ y_i^{\text{obs}} +
\xi^{-1}, \frac{1 + \pi\_{g\[i\]} \mu_i w_i \xi}{1 + \mu_i w_i \xi}
\right). \end{equation}\\

When \\\xi \equiv 0\\, \\\begin{align} & p(y_i^{\text{true}} \mid
y_i^{\text{obs}}, \pi\_{g\[i\]}, \mu_i, w_i) \\ & \propto
p(y_i^{\text{obs}} \mid y_i^{\text{true}}, \pi\_{g\[i\]}, \mu_i, w_i)
p(y_i^{\text{true}} \mid \pi\_{g\[i\]}, \mu_i, w_i) \\ & =
\text{Binomial}(y_i^{\text{obs}} \mid y_i^{\text{true}}, \pi\_{g\[i\]})
\times \text{Poisson}(y_i^{\text{true}} \mid \mu_i w_i) \\ & =
\frac{y_i^{\text{true}}!}{y_i^{\text{obs}}! (y_i^{\text{true}} -
y_i^{\text{obs}})!} \pi\_{g\[i\]}^{y_i^{\text{obs}}}
(1-\pi\_{g\[i\]})^{y_i^{\text{true}}-y_i^{\text{obs}}} \times
\frac{1}{y_i^{\text{true}}!} (\mu_i w_i)^{y_i^{\text{true}}} e^{-\mu_i
w_i} \\ & \propto \frac{1}{(y_i^{\text{true}} - y_i^{\text{obs}})!}
(\[1-\pi\_{g\[i\]}\] \mu_i w_i)^{y_i^{\text{true}}}, \end{align}\\ which
is the kernel for the distribution \\\begin{equation} \text{Poisson}(
y_i^{\text{true}} - y_i^{\text{obs}} \mid \[1 - \pi\_{g\[i\]}\] \mu_i
w_i). \end{equation}\\

#### 14.3.2 Derivation of \\y_i^{\text{true}} \mid y_i^{\text{obs}}, \kappa\_{g\[i\]}, \mu_i, \xi, w_i\\ in overcount-only model

Derivation of formula from Section [8.3](#sec:datamod-pois-over).

Conditional on \\\gamma_i, \kappa\_{g\[i\]}, w_i\\, the quantities
\\y_i^{\text{true}}\\ and \\\epsilon_i\\ are independent Poisson
variates, \\\begin{align} y_i^{\text{true}} & \sim
\text{Poisson}(\gamma_i w_i) \\ \epsilon_i & \sim
\text{Poisson}(\kappa\_{g\[i\]} \gamma_i w_i), \end{align}\\ with
\\y_i^{\text{true}} + \epsilon_i = y_i^{\text{obs}}\\, implying that,
\\\begin{align} p(y_i^{\text{true}} \mid y_i^{\text{obs}}, \gamma_i,
\kappa\_{g\[i\]}, w_i) & = \text{Binomial}\left(y_i^{\text{true}}
\\\middle\|\\ y_i^{\text{obs}}, \frac{ \gamma_i w_i}{\gamma_i w_i +
\kappa\_{g\[i\]} \gamma_i w_i}\right) \\ & =
\text{Binomial}\left(y_i^{\text{true}} \\\middle\|\\ y_i^{\text{obs}},
\frac{1}{1 + \kappa\_{g\[i\]}} \right). \end{align}\\ The value of
\\y_i^{\text{true}}\\ does not depend on \\\gamma_i\\, and hence does
not depend on the determinants of \\\gamma_i\\, that is, on \\\mu_i\\
and \\\xi\\. We therefore have \\\begin{align} p(y_i^{\text{true}} \mid
y_i^{\text{obs}}, \mu_i, \xi, \kappa\_{g\[i\]}, w_i) & =
\text{Binomial}\left(y_i^{\text{true}} \\\middle\|\\ y_i^{\text{obs}},
\frac{1}{1 + \kappa\_{g\[i\]}} \right). \end{align}\\

#### 14.3.3 Derivation of \\u_i \mid y_i^{\text{obs}}, \pi\_{g\[i\]}, \kappa\_{h\[i\]}, \mu_i, \xi, w_i\\

Derivation of formula from Section [8.4](#sec:datamod-pois-miscount).

Conditional on \\\gamma_i, \pi\_{g\[i\]}, \kappa\_{h\[i\]}, w_i\\, the
quantities \\u_i\\ and \\v_i\\ are independent Poisson variates,
\\\begin{align} u_i & \sim \text{Poisson}(\pi\_{g\[i\]} \gamma_i w_i) \\
v_i & \sim \text{Poisson}(\kappa\_{h\[i\]} \gamma_i w_i), \end{align}\\
with \\u_i + v_i = y_i^{\text{obs}}\\, implying that, \\\begin{align}
p(u_i \mid y_i^{\text{obs}}, \gamma_i, \pi\_{g\[i\]}, \kappa\_{h\[i\]},
w_i) & = \text{Binomial}\left(u_i \\\middle\|\\ y_i^{\text{obs}},
\frac{\pi\_{g\[i\]} \gamma_i w_i}{\pi\_{g\[i\]} \gamma_i w_i +
\kappa\_{h\[i\]} \gamma_i w_i}\right) \\ & = \text{Binomial}\left(u_i
\\\middle\|\\ y_i^{\text{obs}}, \frac{\pi\_{g\[i\]}}{\pi\_{g\[i\]} +
\kappa\_{h\[i\]}} \right). \end{align}\\ The value of \\u_i\\ does not
depend on \\\gamma_i\\, and hence does not depend on \\\mu_i\\ and
\\\xi\\, the determinants of \\\gamma_i\\. We therefore have
\\\begin{align} p(u_i \mid y_i^{\text{obs}}, \mu_i, \xi, \pi\_{g\[i\]},
\kappa\_{h\[i\]}, w_i) & = \text{Binomial}\left(u_i \\\middle\|\\
y_i^{\text{obs}}, \frac{\pi\_{g\[i\]}}{\pi\_{g\[i\]} + \kappa\_{h\[i\]}}
\right) \end{align}\\

#### 14.3.4 Derivation of \\y_i^{\text{true}} \mid u_i, y_i^{\text{obs}}, \pi\_{g\[i\]}, \kappa\_{h\[i\]}, \mu_i, w_i, \xi\\

Derivation of formula from Section [8.4](#sec:datamod-pois-miscount).

Let \\m_i = y_i^{\text{true}} - u_i\\ and \\v_i = y_i^{\text{obs}} -
u_i\\. Conditional on \\\gamma_i\\, \\m_i\\, \\u_i\\, and \\v_i\\ are
independent Poisson variates, \\\begin{align} m_i & \sim
\text{Poisson}((1 - \pi\_{g\[i\]}) \gamma_i w_i), \\ u_i & \sim
\text{Poisson}(\pi\_{g\[i\]} \gamma_i w_i), \\ v_i & \sim
\text{Poisson}(\kappa\_{h\[i\]} \gamma_i w_i). \end{align}\\ Thus
\\m_i\\ is independent of \\u_i\\ and \\y_i^{\text{obs}}\\ given
\\\gamma_i\\, and \\\begin{equation} m_i \mid \gamma_i, u_i,
y_i^{\text{obs}} \sim \text{Poisson}((1 - \pi\_{g\[i\]}) \gamma_i w_i).
\end{equation}\\ The conditional distribution of \\u_i\\ given
\\y_i^{\text{obs}}\\ and \\\gamma_i\\ does not depend on \\\gamma_i\\,
so \\\gamma_i \mid u_i, y_i^{\text{obs}}\\ has the same distribution as
\\\gamma_i \mid y_i^{\text{obs}}\\.

When \\\xi \> 0\\, \\y_i^{\text{obs}} \mid \gamma_i \sim
\text{Poisson}((\pi\_{g\[i\]} + \kappa\_{h\[i\]}) \gamma_i w_i)\\ and
\\\gamma_i \sim \text{Gamma}(\xi^{-1}, (\mu_i \xi)^{-1})\\. The
posterior is \\\begin{equation} \gamma_i \mid y_i^{\text{obs}} \sim
\text{Gamma}\left(\xi^{-1} + y_i^{\text{obs}},\\ (\mu_i \xi)^{-1} +
(\pi\_{g\[i\]} + \kappa\_{h\[i\]}) w_i\right). \end{equation}\\ Mixing
the Poisson distribution for \\m_i\\ over this posterior gives
\\\begin{align} p(m_i \mid y_i^{\text{obs}}) & \propto \frac{\[(1 -
\pi\_{g\[i\]}) w_i\]^{m_i}}{m_i!} \int \gamma_i^{m_i +
y_i^{\text{obs}} + \xi^{-1} - 1} \exp\left( - \left\[ (\mu_i \xi)^{-1} +
(1 + \kappa\_{h\[i\]}) w_i \right\] \gamma_i \right) d\gamma_i \\ &
\propto \frac{\Gamma(m_i + y_i^{\text{obs}} + \xi^{-1})}{m_i!} \left(
\frac{(1 - \pi\_{g\[i\]}) w_i}{(\mu_i \xi)^{-1} + (1 + \kappa\_{h\[i\]})
w_i} \right)^{m_i}. \end{align}\\ This is the kernel of
\\\begin{equation} \text{NegBinom}\left( m_i \\\middle\|\\
y_i^{\text{obs}} + \xi^{-1}, \frac{1 + (\pi\_{g\[i\]} +
\kappa\_{h\[i\]}) \mu_i w_i \xi}{1 + (1 + \kappa\_{h\[i\]}) \mu_i w_i
\xi} \right). \end{equation}\\ The distribution is determined by
\\y_i^{\text{obs}}\\.

When \\\xi \equiv 0\\, \\\gamma_i\\ is fixed at \\\mu_i\\, so
\\\begin{equation} m_i \sim \text{Poisson}((1 - \pi\_{g\[i\]}) \mu_i
w_i). \end{equation}\\

#### 14.3.5 Derivation of \\p(y_i^{\text{true}} \mid y_i^{\text{obs}}, m\_{g\[i\]}, \mu_i, w_i)\\

Derivation of formula from Section [8.5](#sec:datamod-pois-noise).

\\\begin{align} p(y_i^{\text{true}} \mid y_i^{\text{obs}}, m\_{g\[i\]},
\mu_i, w_i) &\propto p(y_i^{\text{obs}} \mid y_i^{\text{true}},
m\_{g\[i\]}) \\ p(y_i^{\text{true}} \mid \mu_i, w_i) \\\[6pt\] &\propto
I\_{\lvert y_i^{\text{true}} - y_i^{\text{obs}} \rvert}(2 m\_{g\[i\]})
\\ \frac{(\mu_i w_i)^{y_i^{\text{true}}}}{y_i^{\text{true}}!}
\end{align}\\

#### 14.3.6 Derivation of \\p(w_i^{\text{true}} \mid w_i^{\text{obs}})\\ in Section [8.6](#sec:datamod-pois-off)

Assume have no prior information on \\w_i^{\text{true}}\\, so that
\\w_i^{\text{true}} \sim \text{Unif}(0, \infty)\\. Let \\A = 2 +
d\_{g\[i\]}^{-1}\\ and \$B = (1 + d\_{g\[i\]}^{-1}) \$.

\\\begin{align} p(w_i^{\text{true}} \mid w_i^{\text{obs}}) & \propto
p(w_i^{\text{obs}} \mid w_i^{\text{true}}) p(w_i^{\text{true}}) \\ &
\propto p(w_i^{\text{obs}} \mid w_i^{\text{true}}) \\ & =
\text{InvGamma}(A, B w_i^{\text{true}}) \\ & = \frac{(B
w_i^{\text{true}})^A}{\Gamma(A)} (w_i^{\text{obs}})^{-A-1} \exp
\left(-\frac{B w_i^{\text{true}}}{w_i^{\text{obs}}} \right) \\ & \propto
(w_i^{\text{true}})^A \exp \left(-\frac{B}{w_i^{\text{obs}}}
w_i^{\text{true}} \right) \\ & \propto \text{Gamma}(w_i^{\text{true}}
\mid A + 1, B \[w_i^{\text{obs}}\]^{-1} ) \\ & =
\text{Gamma}(w_i^{\text{true}} \mid 3 + d\_{g\[i\]}^{-1}, (1 +
d\_{g\[i\]}^{-1}) \[w_i^{\text{obs}}\]^{-1}) \end{align}\\ as required.

#### 14.3.7 Derivation of \\y_i^{\text{true}} \mid y_i^{\text{obs}}, \pi\_{g\[i\]}, \mu_i, w_i\\

Derivation of formula from Section [8.7](#sec:datamod-binom).

\\\begin{align} & p(y_i^{\text{true}} \mid y_i^{\text{obs}},
\pi\_{g\[i\]}, \mu_i, w_i) \\ & \propto p(y_i^{\text{obs}} \mid
y_i^{\text{true}}, \pi\_{g\[i\]}) \times p(y_i^{\text{true}} \mid \mu_i,
w_i) \\ & = \text{Binomial}(y_i^{\text{obs}} \mid y_i^{\text{true}},
\pi\_{g\[i\]}) \times \text{Binomial}(y_i^{\text{true}} \mid w_i, \mu_i)
\\ & = \binom{y_i^{\text{true}}}{y_i^{\text{obs}}}
\pi\_{g\[i\]}^{y_i^{\text{obs}}} (1-\pi\_{g\[i\]})^{y_i^{\text{true}} -
y_i^{\text{obs}}} \times \binom{w_i}{y_i^{\text{true}}}
\mu_i^{y_i^{\text{true}}} (1 - \mu_i)^{w_i-y_i^{\text{true}}} \\ &
\propto \frac{1}{(y_i^{\text{true}}-y_i^{\text{obs}})!
(w_i-y_i^{\text{true}})!}\\
\left(\frac{\[1-\pi\_{g\[i\]}\]\mu_i}{1-\mu_i}\right)^{y_i^{\text{true}}},
\end{align}\\ which is the kernel for the distribution
\\\begin{equation} \text{Binomial}\left(y_i^{\text{true}} -
y_i^{\text{obs}} \\\middle\|\\ w_i - y_i^{\text{obs}}, \frac{\[1 -
\pi\_{g\[i\]}\] \mu_i}{1-\pi\_{g\[i\]} \mu_i}\right). \end{equation}\\

## References

Barndorff-Nielsen, O., and G. Schou. 1973. “On the Parametrization of
Autoregressive Models by Partial Autocorrelations.” *Journal of
Multivariate Analysis* 3 (4): 408–19.

Hyndman, Rob J, and Yeasmin Khandakar. 2008. “Automatic Time Series
Forecasting: The Forecast Package for R.” *Journal of Statistical
Software* 26 (3): 1–22. <https://doi.org/10.18637/jss.v027.i03>.

Monahan, John F. 1984. “A Note on Enforcing Stationarity in
Autoregressive-Moving Average Models.” *Biometrika* 71 (2): 403–4.

Norton, Richard A, J Andrés Christen, and Colin Fox. 2018. “Sampling
Hyperparameters in Hierarchical Models: Improving on Gibbs for
High-Dimensional Latent Fields and Large Datasets.” *Communications in
Statistics-Simulation and Computation* 47 (9): 2639–55.

Simpson, Dan. 2022. *Priors Part 4: Specifying Priors That Appropriately
Penalise Complexity*.
[Https://dansblog.netlify.app/posts/2022-08-29-priors4/priors4.html](https://dansblog.netlify.app/posts/2022-08-29-priors4/priors4.html).

Wood, Simon N. 2017. *Generalized Additive Models: An Introduction with
R*. Chapman; Hall/CRC.
