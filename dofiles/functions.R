
traj_dif <- function(tau.b){
  Y <- attr(tau.b, which = "setup")$Y
  over <- 0
  weights <- attr(tau.b, which = "weights")
  N0 = attr(tau.b, which = "setup")$N0 
  N1 = nrow(attr(tau.b, which = "setup")$Y) - N0
  T0 = attr(tau.b, which = "setup")$T0
  T1 = ncol(attr(tau.b, which = "setup")$Y) - T0
  Y <- Y - contract3(attr(tau.b, which = "setup")$X, weights$beta)     
  lambda.synth = c(weights$lambda, rep(0, T1))
  lambda.target = c(rep(0, T0), rep(1 / T1, T1))
  omega.synth = c(weights$omega, rep(0, N1))
  omega.target = c(rep(0, N0), rep(1 / N1, N1))
  intercept.offset = over * c((omega.target - omega.synth) %*% Y %*% lambda.synth)
  obs.trajectory = as.numeric(omega.target %*% Y)
  syn.trajectory = as.numeric(omega.synth %*% Y) + intercept.offset
  
  mpre <- weights$lambda%*%(obs.trajectory[1:T0] - syn.trajectory[1:T0]) # meanpre_o
  dif <- obs.trajectory - syn.trajectory
  dif <- dif - c(mpre) 
  outcome <- cbind(obs.trajectory, syn.trajectory, dif)
return(outcome)  
}

traj_dif_norm <- function(tau.b){
  Y <- attr(tau.b, which = "setup")$Y
  over <- 0
  weights <- attr(tau.b, which = "weights")
  N0 = attr(tau.b, which = "setup")$N0 
  N1 = nrow(attr(tau.b, which = "setup")$Y) - N0
  T0 = attr(tau.b, which = "setup")$T0
  T1 = ncol(attr(tau.b, which = "setup")$Y) - T0
  Y <- Y - contract3(attr(tau.b, which = "setup")$X, weights$beta)     
  lambda.synth = c(weights$lambda, rep(0, T1))
  lambda.target = c(rep(0, T0), rep(1 / T1, T1))
  omega.synth = c(weights$omega, rep(0, N1))
  omega.target = c(rep(0, N0), rep(1 / N1, N1))
  intercept.offset = over * c((omega.target - omega.synth) %*% Y %*% lambda.synth)
  obs.trajectory = as.numeric(omega.target %*% Y)
  syn.trajectory = as.numeric(omega.synth %*% Y) + intercept.offset
  obs.trajectory = (obs.trajectory - obs.trajectory[13]) / obs.trajectory[13] * 100
  syn.trajectory = (syn.trajectory - syn.trajectory[13]) / syn.trajectory[13] * 100
  mpre <- weights$lambda%*%(obs.trajectory[1:T0] - syn.trajectory[1:T0]) # meanpre_o
  dif <- obs.trajectory - syn.trajectory
  dif <- dif - c(mpre) 
  outcome <- cbind(obs.trajectory, syn.trajectory, dif)
return(outcome)  
}


bootstrap_sample = function(estimate, replications) {
  setup = attr(estimate, 'setup')
  opts = attr(estimate, 'opts')
  weights = attr(estimate, 'weights')
  if (setup$N0 == nrow(setup$Y) - 1) { return(NA) }
  theta = function(ind) {
    if(all(ind <= setup$N0) || all(ind > setup$N0)) { NA }
    else {
      weights.boot = weights
      weights.boot$omega = sum_normalize(weights$omega[sort(ind[ind <= setup$N0])])
      do.call(synthdid_estimate, c(list(Y=setup$Y[sort(ind),], 
                                        N0=sum(ind <= setup$N0), 
                                        T0=setup$T0, 
                                        X=setup$X[sort(ind), ,], 
                                        weights=weights.boot), 
                                   opts))
    }
  }
  outdata <- list()
  count = 0
  while(count < replications) {
    outdata[[paste0("tau_", count + 1)]] = theta(sample(1:nrow(setup$Y), 
                                                        replace=TRUE))
    if(!is.na(outdata[[paste0("tau_", count + 1)]])) { count = count+1 }
  }
  outdata
}

sum_normalize = function(x) {
  if(sum(x) != 0) { x / sum(x) }
  else { rep(1/length(x), length(x)) }
}

sparsify_function = function (v) {
  v[v <= max(v)/4] = 0
  v/sum(v)
}

collapsed.form = function (Y, N0, T0) {
  N = nrow(Y)
  T = ncol(Y)
  rbind(cbind(Y[1:N0, 1:T0, drop = FALSE], 
              rowMeans(Y[1:N0, (T0 + 1):T, drop = FALSE])), 
        cbind(t(colMeans(Y[(N0 + 1):N, 1:T0, drop = FALSE])),
              mean(Y[(N0 + 1):N, (T0 + 1):T, drop = FALSE])))
}

pairwise.sum.decreasing = function(x, y) {
  na.x = is.na(x)
  na.y = is.na(y)
  x[is.na(x)] = min(x[!na.x])
  y[is.na(y)] = min(y[!na.y])
  pairwise.sum = x + y
  pairwise.sum[na.x & na.y] = NA
  pairwise.sum
}

setOldClass("synthdid_estimate")
get_slot = function(name) { function(object) { object[[name]] } }
setGeneric('weights')
setGeneric('Y',      get_slot('Y'))
setGeneric('lambda', get_slot('lambda'))
setGeneric('omega',  get_slot('omega'))
setMethod(weights, signature='synthdid_estimate',  definition=function(object) { attr(object, 'weights') })
setMethod(Y,       signature='synthdid_estimate',  definition=function(object) { attr(object, 'setup')$Y })
setMethod(lambda,  signature='synthdid_estimate',  definition=function(object) { lambda(weights(object)) })
setMethod(omega,   signature='synthdid_estimate',  definition=function(object) { omega(weights(object))  })


random.low.rank = function() {
  n_0 <- 100
  n_1 <- 10
  T_0 <- 120
  T_1 <- 20
  n <- n_0 + n_1
  T <- T_0 + T_1
  tau <- 1
  sigma <- .5
  rank <- 2
  rho <- 0.7
  var <- outer(1:T, 1:T, FUN=function(x, y) rho^(abs(x-y)))
  
  W <- (1:n > n_0) %*% t(1:T > T_0)
  U <- matrix(rpois(rank * n, sqrt(sample(1:n)) / sqrt(n)), n, rank)
  V <- matrix(rpois(rank * T, sqrt(1:T) / sqrt(T)), T, rank)
  alpha <- outer(10*sample(1:n)/n, rep(1,T))
  beta <-  outer(rep(1,n), 10*(1:T)/T)
  mu <- U %*% t(V) + alpha + beta
  error <- mvtnorm::rmvnorm(n, sigma = var, method = "chol")
  Y <- mu + tau * W  + sigma * error
  rownames(Y) = 1:n
  colnames(Y) = 1:T
  list(Y=Y, L=mu, N0=n_0, T0=T_0)
}

contract3 = function(X, v) {
  stopifnot(length(dim(X)) == 3, dim(X)[3] == length(v))
  out = array(0, dim = dim(X)[1:2])
  if (length(v) == 0) { return(out) }
  for (ii in 1:length(v)) {
    out = out + v[ii] * X[, , ii]
  }
  return(out)
}

sc.weight.fw = function (Y, 
                         zeta, 
                         intercept = TRUE, 
                         lambda = NULL, 
                         min.decrease = 0.001, 
                         max.iter = 1000) {
  T0 = ncol(Y) - 1
  N0 = nrow(Y)
  if (is.null(lambda)) {
    lambda = rep(1/T0, T0)
  }
  if (intercept) {
    Y = apply(Y, 2, function(col) {
      col - mean(col)
    })
  }
  t = 0
  vals = rep(NA, max.iter)
  A = Y[, 1:T0]
  b = Y[, T0 + 1]
  eta = N0 * Re(zeta^2)
  while (t < max.iter && (t < 2 || vals[t - 1] - vals[t] > 
                          min.decrease^2)) {
    t = t + 1
    lambda.p = fw.step(A, lambda, b, eta)
    lambda = lambda.p
    err = Y[1:N0, ] %*% c(lambda, -1)
    vals[t] = Re(zeta^2) * sum(lambda^2) + sum(err^2)/N0
  }
  list(lambda = lambda, vals = vals)
}

fw.step = function (A, x, b, eta, alpha = NULL) {
  Ax = A %*% x
  half.grad = t(Ax - b) %*% A + eta * x
  i = which.min(half.grad)
  if (!is.null(alpha)) {
    x = x * (1 - alpha)
    x[i] = x[i] + alpha
    return(x)
  }
  else {
    d.x = -x
    d.x[i] = 1 - x[i]
    if (all(d.x == 0)) {
      return(x)
    }
    d.err = A[, i] - Ax
    step = -t(c(half.grad)) %*% d.x/(sum(d.err^2) + eta * 
                                       sum(d.x^2))
    constrained.step = min(1, max(0, step))
    return(x + constrained.step * d.x)
  }
}

pairwise.sum.decreasing = function (x, y) {
  na.x = is.na(x)
  na.y = is.na(y)
  x[is.na(x)] = min(x[!na.x])
  y[is.na(y)] = min(y[!na.y])
  pairwise.sum = x + y
  pairwise.sum[na.x & na.y] = NA
  pairwise.sum
}

synthdid_estimate = function (Y, N0, T0, X = array(dim = c(dim(Y), 0)), 
                              noise.level = sd(apply(Y[1:N0,1:T0], 1, diff)), 
                              eta.omega = ((nrow(Y) - N0) * (ncol(Y) - T0))^(1/4), 
                              eta.lambda = 1e-06, 
                              zeta.omega = eta.omega * noise.level, 
                              zeta.lambda = eta.lambda * noise.level, omega.intercept = TRUE, 
                              lambda.intercept = TRUE, weights = list(omega = NULL, lambda = NULL), 
                              update.omega = is.null(weights$omega), update.lambda = is.null(weights$lambda), 
                              min.decrease = 1e-05 * noise.level, max.iter = 10000, sparsify = sparsify_function, 
                              max.iter.pre.sparsify = 100) {
  stopifnot(nrow(Y) > N0, ncol(Y) > T0, length(dim(X)) %in% 
              c(2, 3), dim(X)[1:2] == dim(Y), is.list(weights), is.null(weights$lambda) || 
              length(weights$lambda) == T0, is.null(weights$omega) || 
              length(weights$omega) == N0, !is.null(weights$lambda) || 
              update.lambda, !is.null(weights$omega) || update.omega)
  if (length(dim(X)) == 2) {
    dim(X) = c(dim(X), 1)
  }
  if (is.null(sparsify)) {
    max.iter.pre.sparsify = max.iter
  }
  N1 = nrow(Y) - N0
  T1 = ncol(Y) - T0
  if (dim(X)[3] == 0) {
    weights$vals = NULL
    weights$lambda.vals = NULL
    weights$omega.vals = NULL
    if (update.lambda) {
      Yc = collapsed.form(Y, N0, T0)
      lambda.opt = sc.weight.fw(Yc[1:N0, ], zeta = zeta.lambda, 
                                intercept = lambda.intercept, lambda = weights$lambda, 
                                min.decrease = min.decrease, max.iter = max.iter.pre.sparsify)
      if (!is.null(sparsify)) {
        lambda.opt = sc.weight.fw(Yc[1:N0, ], zeta = zeta.lambda, 
                                  intercept = lambda.intercept, lambda = sparsify(lambda.opt$lambda), 
                                  min.decrease = min.decrease, max.iter = max.iter)
      }
      weights$lambda = lambda.opt$lambda
      weights$lambda.vals = lambda.opt$vals
      weights$vals = lambda.opt$vals
    }
    if (update.omega) {
      Yc = collapsed.form(Y, N0, T0)
      omega.opt = sc.weight.fw(t(Yc[, 1:T0]), zeta = zeta.omega, 
                               intercept = omega.intercept, lambda = weights$omega, 
                               min.decrease = min.decrease, max.iter = max.iter.pre.sparsify)
      if (!is.null(sparsify)) {
        omega.opt = sc.weight.fw(t(Yc[, 1:T0]), zeta = zeta.omega, 
                                 intercept = omega.intercept, lambda = sparsify(omega.opt$lambda), 
                                 min.decrease = min.decrease, max.iter = max.iter)
      }
      weights$omega = omega.opt$lambda
      weights$omega.vals = omega.opt$vals
      if (is.null(weights$vals)) {
        weights$vals = omega.opt$vals
      }
      else {
        weights$vals = pairwise.sum.decreasing(weights$vals, 
                                               omega.opt$vals)
      }
    }
  }
  else {
    Yc = collapsed.form(Y, N0, T0)
    Xc = apply(X, 3, function(Xi) {
      collapsed.form(Xi, N0, T0)
    })
    dim(Xc) = c(dim(Yc), dim(X)[3])
    weights = sc.weight.fw.covariates(Yc, Xc, zeta.lambda = zeta.lambda, 
                                      zeta.omega = zeta.omega, lambda.intercept = lambda.intercept, 
                                      omega.intercept = omega.intercept, min.decrease = min.decrease, 
                                      max.iter = max.iter, lambda = weights$lambda, omega = weights$omega, 
                                      update.lambda = update.lambda, update.omega = update.omega)
  }
  X.beta = contract3(X, weights$beta)
  estimate = t(c(-weights$omega, rep(1/N1, N1))) %*% (Y - X.beta) %*% 
    c(-weights$lambda, rep(1/T1, T1))
  class(estimate) = "synthdid_estimate"
  attr(estimate, "estimator") = "synthdid_estimate"
  attr(estimate, "weights") = weights
  attr(estimate, "setup") = list(Y = Y, X = X, N0 = N0, 
                                 T0 = T0)
  attr(estimate, "opts") = list(zeta.omega = zeta.omega, 
                                zeta.lambda = zeta.lambda, omega.intercept = omega.intercept, 
                                lambda.intercept = lambda.intercept, update.omega = update.omega, 
                                update.lambda = update.lambda, min.decrease = min.decrease, 
                                max.iter = max.iter)
  return(estimate)
}

synthdid_plot = function(estimates, treated.name = 'treated', control.name = 'synthetic control', 
                         spaghetti.units = c(), spaghetti.matrices = NULL,
                         facet = NULL, facet.vertical = TRUE, lambda.comparable = !is.null(facet), overlay = 0,
                         lambda.plot.scale = 3, trajectory.linetype = 1, effect.curvature = .3, line.width = .5, guide.linetype = 2, point.size = 1,
                         trajectory.alpha = .5, diagram.alpha = .95, effect.alpha = .95, onset.alpha = .3, ci.alpha=.3,
                         spaghetti.line.width = .2, spaghetti.label.size = 2, 
                         spaghetti.line.alpha = .3, spaghetti.label.alpha = .5,
                         se.method='jackknife', alpha.multiplier = NULL) {
  if (requireNamespace("ggplot2", quietly = TRUE)) {
    .ignore <- tryCatch(attachNamespace("ggplot2"), error = function(e) e)
  } else {
    stop("Plotting requires the package `ggplot2`. Install it to use this function.")
  }
  if (class(estimates) == 'synthdid_estimate') { estimates = list(estimates) }
  if (is.null(names(estimates))) { names(estimates) = sprintf('estimate %d', 1:length(estimates)) }
  if (is.null(alpha.multiplier)) { alpha.multiplier = rep(1, length(estimates)) }
  if (!is.null(spaghetti.matrices) && length(spaghetti.matrices) != length(estimates)) { stop('spaghetti.matrices must be the same length as estimates') }
  multiple.frames = length(overlay) > 1
  treated = 1
  control = 2
  groups = factor(c(control, treated), labels = c(control.name, treated.name))
  estimate.factors = factor(1:(length(estimates) + 1), labels = c(treated.name, names(estimates)))
  facet_factors = if (is.null(facet)) {
    factor(1:length(estimates), labels = names(estimates))
  } else {
    factor(facet, levels = 1:length(unique(facet)), labels = unique(facet))
  }
  grid = expand.grid(estimate = 1:length(estimates), overlay = 1:length(overlay))
  plot.descriptions = lapply(1:nrow(grid), function(row) {
    est = estimates[[grid$estimate[row]]]
    over = overlay[grid$overlay[row]]
    se = if(se.method == 'none') { NA } else { sqrt(vcov.synthdid_estimate(est, method=se.method)) }
    setup = attr(est, 'setup')
    weights = attr(est, 'weights')
    Y = setup$Y - contract3(setup$X, weights$beta)
    N0 = setup$N0; N1 = nrow(Y) - N0
    T0 = setup$T0; T1 = ncol(Y) - T0
    
    lambda.synth = c(weights$lambda, rep(0, T1))
    lambda.target = c(rep(0, T0), rep(1 / T1, T1))
    omega.synth = c(weights$omega, rep(0, N1))
    omega.target = c(rep(0, N0), rep(1 / N1, N1))
    
    # pull estimate-specific overlay from attribute if present
    # if we're given a synthetic control estimate or overlay is one, take note: we'll plot it differently
    if (!is.null(attr(est, 'overlay'))) { over = attr(est, 'overlay') } 
    is.sc = all(weights$lambda == 0) || over==1
    
    intercept.offset = over * c((omega.target - omega.synth) %*% Y %*% lambda.synth)
    obs.trajectory = as.numeric(omega.target %*% Y)
    syn.trajectory = as.numeric(omega.synth %*% Y) + intercept.offset
    spaghetti.trajectories = Y[rownames(Y) %in% spaghetti.units, , drop=FALSE] 
    if(!is.null(spaghetti.matrices)) {
      more.spaghetti.trajectories = spaghetti.matrices[[grid$estimate[row]]]	
      if(ncol(more.spaghetti.trajectories) != ncol(Y)) { stop('The elements of spaghetti.matrices must be matrices with the same number of columns as Y') }
      if(is.null(rownames(more.spaghetti.trajectories))) { stop('The elements of the list spaghetti.matrices must have named rows') }
      spaghetti.trajectories = rbind(spaghetti.trajectories, more.spaghetti.trajectories)
    } 
    
    treated.post = omega.target %*% Y %*% lambda.target
    treated.pre = omega.target %*% Y %*% lambda.synth
    control.post = omega.synth %*% Y %*% lambda.target + intercept.offset
    control.pre = omega.synth %*% Y %*% lambda.synth + intercept.offset
    sdid.post = as.numeric(control.post + treated.pre - control.pre)
    
    time = as.numeric(timesteps(Y))
    if (length(time) == 0 || !all(is.finite(time))) { time = 1:(T0 + T1) }
    pre.time = lambda.synth %*% time
    post.time = lambda.target %*% time
    
    # construct objects on graph
    lines = data.frame(x = rep(time, 2),
                       y = c(obs.trajectory, syn.trajectory),
                       color = rep(groups[c(treated, control)], each = length(time)))
    points = data.frame(x = c(post.time, post.time), y = c(treated.post, sdid.post), color = groups[c(treated, control)])
    did.points = data.frame(x = c(pre.time, pre.time, post.time, post.time),
                            y = c(treated.pre, control.pre, control.post, treated.post),
                            color = groups[c(treated, control, control, treated)])
    did.segments = data.frame(x = c(pre.time, pre.time),
                              xend = c(post.time, post.time),
                              y = c(control.pre, treated.pre),
                              yend = c(control.post, treated.post),
                              color = groups[c(control, treated)])
    hallucinated.segments = data.frame(x = pre.time, xend = post.time, y = treated.pre, yend = sdid.post)
    guide.segments = data.frame(x = c(pre.time, post.time),
                                xend = c(pre.time, post.time),
                                y = c(control.pre, control.post),
                                yend = c(treated.pre, sdid.post))
    arrows = data.frame(x = post.time, xend = post.time, y = sdid.post, yend = treated.post, 
                        xscale = max(time) - post.time, color = groups[control])
    ub.arrows = data.frame(x = post.time, xend = post.time, y = sdid.post + 1.96*se, yend = treated.post, 
                           xscale = max(time) - post.time, color = groups[control])
    lb.arrows = data.frame(x = post.time, xend = post.time, y = sdid.post - 1.96*se, yend = treated.post, 
                           xscale = max(time) - post.time, color = groups[control])
    spaghetti.lines = data.frame(x=rep(time, nrow(spaghetti.trajectories)),
                                 y=as.vector(t(spaghetti.trajectories)),
                                 unit=rep(rownames(spaghetti.trajectories), each=length(time)))
    spaghetti.labels = data.frame(x=rep(time[1], nrow(spaghetti.trajectories)),
                                  y=as.vector(spaghetti.trajectories[,1]), 
                                  unit=rownames(spaghetti.trajectories))
    
    
    T0s = attr(est, 'T0s')
    if (!is.null(T0s)) {
      vlines = data.frame(xintercept = time[T0s])
    } else {
      vlines = data.frame(xintercept = time[T0])
    }
    
    if (lambda.comparable) {
      height = (max(c(obs.trajectory)) - min(c(obs.trajectory))) / lambda.plot.scale
      bottom = min(c(obs.trajectory)) - height
      ribbons = data.frame(x = time[1:T0], ymin = rep(bottom, T0), ymax = bottom + height * lambda.synth[1:T0], color = groups[control])
    } else {
      height = (max(c(obs.trajectory, syn.trajectory)) - min(c(obs.trajectory, syn.trajectory))) / lambda.plot.scale
      bottom = min(c(obs.trajectory, syn.trajectory)) - height
      ribbons = data.frame(x = time[1:T0], ymin = rep(bottom, T0), ymax = bottom + height * lambda.synth[1:T0] / max(lambda.synth), color = groups[control])
    }
    elements = list(lines = lines, points = points, did.segments = did.segments, did.points = did.points,
                    hallucinated.segments = hallucinated.segments, guide.segments = guide.segments,
                    arrows = arrows, lb.arrows = lb.arrows, ub.arrows = ub.arrows, spaghetti.lines=spaghetti.lines, spaghetti.labels=spaghetti.labels,
                    vlines = vlines, ribbons = ribbons)
    lapply(elements, function(x) {
      if(nrow(x) > 0) { 
        x$frame = over
        x$is.sc = is.sc
        x$estimate = estimate.factors[grid$estimate[row] + 1] # offset because the treated pseudo-estimate factor is first
      }
      x
    })
  })
  
  
  one.per.facet = length(unique(facet_factors)) == length(facet_factors)
  concatenate.field = function(field) {
    do.call(rbind, lapply(plot.descriptions, function(desc) {
      element = desc[[field]]
      estimate.factor = element$estimate[1]
      element$facet = facet_factors[as.integer(estimate.factor) - 1] # offset because the treated pseudo-estimate factor is first
      element$show = alpha.multiplier[as.integer(element$estimate) - 1] # "
      element$show[element$color == groups[treated]] = 1 # show treated observations
      # if there are multiple plots per facet, color by estimator rather than by treatment/control
      # make all treated observations the same color, assuming that we're using only one treated observation per facet
      if (!one.per.facet && 'color' %in% colnames(element)) {
        color = element$estimate
        color[element$color == groups[treated]] = estimate.factors[1] # treated `estimate factor'
        element$color = color
      }
      # if there are multiple plots per facet, curve treatment effect arrows so they don't lie on top of one another
      element
    }))
  }
  conc = lapply(names(plot.descriptions[[1]]), concatenate.field)
  names(conc) = names(plot.descriptions[[1]])
  no.sc = function(x) { x[!x$is.sc, ] }
  
  # invoke the geom with 'frame=frame' included in the aesthetic only if there are multiple frames
  # This cuts down on warnings without restricting function.
  #   ggplotly understands frame and uses it to create animations if there are multiple
  #   ggplot2's display doesn't and warns 'ignoring unknown aesthetic' if you include it
  # returns geom(aes, data=data, ...) where aes=base.aes if there's a single frame
  #					    aes=(base.aes, frame=frame) if there's more than one
  with.frame = function(geom, base.aes, data, ...) {
    new.aes = if(multiple.frames) { modifyList(base.aes, aes(frame=frame)) } else { base.aes } 
    do.call(geom, c(list(new.aes, data=data), list(...))) 
  }
  
  p = ggplot() +
    with.frame(geom_line, aes(x = x, y = y, color = color, alpha = trajectory.alpha * show), data = conc$lines, 
               linetype = trajectory.linetype, size = line.width) +
    with.frame(geom_point, aes(x = x, y = y, color = color, alpha = diagram.alpha * show), data = conc$points, 
               shape = 21, size = point.size) +
    with.frame(geom_point, aes(x = x, y = y, color = color, alpha = diagram.alpha * show), data = no.sc(conc$did.points), 
               size = point.size) +
    with.frame(geom_segment, aes(x = x, xend = xend, y = y, yend = yend, color = color, alpha = diagram.alpha * show), data = no.sc(conc$did.segments), 
               size = line.width) +
    with.frame(geom_segment, aes(x = x, xend = xend, y = y, yend = yend, group = estimate, alpha = .6 * diagram.alpha * show), data = no.sc(conc$hallucinated.segments), 
               linetype = guide.linetype, size = line.width, color = 'black') +
    with.frame(geom_segment, aes(x = x, xend = xend, y = y, yend = yend, group = estimate, alpha = .5 * diagram.alpha * show), data = no.sc(conc$guide.segments), 
               size = line.width, linetype = guide.linetype, color = 'black') +
    geom_vline(aes(xintercept = xintercept, alpha = onset.alpha * show), data = conc$vlines, 
               size = line.width, color = 'black') +
    geom_ribbon(aes(x = x, ymin = ymin, ymax = ymax, group = color, fill = color, alpha = .5 * diagram.alpha * show),  data = no.sc(conc$ribbons), 
                color = 'black', size = line.width, show.legend = FALSE) +
    geom_curve(aes(x = x, xend = xend, y = y, yend = yend, alpha = effect.alpha * show), data = conc$arrows, 
               curvature = effect.curvature, color = 'black', size = line.width, arrow = arrow(length = unit(.2, 'cm'))) + 
    geom_curve(aes(x = x, xend = xend, y = y, yend = yend, alpha = ci.alpha * show), data = conc$ub.arrows, na.rm=TRUE,
               curvature = effect.curvature, color = 'black', size = line.width, arrow = arrow(length = unit(.2, 'cm'))) + 
    geom_curve(aes(x = x, xend = xend, y = y, yend = yend, alpha = ci.alpha * show), data = conc$lb.arrows, na.rm=TRUE, 
               curvature = effect.curvature, color = 'black', size = line.width, arrow = arrow(length = unit(.2, 'cm')))
  
  # plot spaghetti if there is any
  if(nrow(conc$spaghetti.labels) > 0) {
    p = p + geom_text(aes(x=x, y=y, label = unit, alpha = spaghetti.label.alpha * show), data = conc$spaghetti.labels,
                      color='black', size=spaghetti.label.size) + 
      geom_line(aes(x=x, y=y, group = unit, alpha = spaghetti.line.alpha * show),  data = conc$spaghetti.lines,
                color='black', size=spaghetti.line.width) 
  }
  
  # facet if we want multiple facets
  if (!all(conc$lines$facet == conc$lines$facet[1])) {
    if (facet.vertical) { p = p + facet_grid(facet ~ ., scales = 'free_y') }
    else { p = p + facet_grid(. ~ facet) }
  }
  # if only one estimate per facet, exclude estimate-denoting linetype from legend
  if (is.null(facet)) { p = p + guides(linetype = 'none') }
  
  # if timesteps(Y) is a date, the x coordinates in our plot are as.numeric(timesteps(Y))
  # that's in units of days since the unix epoch: 1970-01-01
  # to improve readability, display ticks as Dates
  p = tryCatch({
    as.Date(colnames(attr(estimates[[1]], 'setup')$Y))
    p + scale_x_continuous(labels = function(time) { as.Date(time, origin = '1970-01-01') })
  }, error = function(e) { p })
  
  p + xlab('') + ylab('') + labs(color = '', fill = '') + scale_alpha(guide = 'none') +
    theme_light() + theme(legend.direction = "horizontal", legend.position = "top")
}

timesteps = function(Y) {
  tryCatch({
    as.Date(colnames(Y))
  }, error = function(e) { colnames(Y) })
}

panel.matrices = function(panel, unit = 1, time = 2, outcome = 3, treatment = 4, treated.last = TRUE) {
  # TODO: add support for covariates X, i.e. could keep all other columns
  keep = c(unit, time, outcome, treatment)
  if (!all(keep %in% 1:ncol(panel) | keep %in% colnames(panel))) {
    stop("Column identifiers should be either integer or column names in `panel`.")
  }
  index.to.name = function(x) { if(x %in% 1:ncol(panel)) { colnames(panel)[x] } else { x } }
  unit = index.to.name(unit)
  time = index.to.name(time)
  outcome = index.to.name(outcome)
  treatment = index.to.name(treatment)
  keep = c(unit, time, outcome, treatment)

  panel = panel[keep]
  if (!is.data.frame(panel)){
    stop("Unsupported input type `panel.`")
  }
  if (anyNA(panel)) {
    stop("Missing values in `panel`.")
  }
  if (length(unique(panel[, treatment])) == 1) {
    stop("There is no variation in treatment status.")
  }
  if (!all(panel[, treatment] %in% c(0, 1))) {
    stop("The treatment status should be in 0 or 1.")
  }
  # Convert potential factor/date columns to character
  panel = data.frame(
    lapply(panel, function(col) {if (is.factor(col) || inherits(col, "Date")) as.character(col) else col}), stringsAsFactors = FALSE
  )
  val <- as.vector(table(panel[, unit], panel[, time]))
  if (!all(val == 1)) {
    stop("Input `panel` must be a balanced panel: it must have an observation for every unit at every time.")
  }

  panel = panel[order(panel[, unit], panel[, time]), ]
  num.years = length(unique(panel[, time]))
  num.units = length(unique(panel[, unit]))
  Y = matrix(panel[,outcome], num.units, num.years, byrow = TRUE,
             dimnames = list(unique(panel[,unit]), unique(panel[,time])))
  W = matrix(panel[,treatment], num.units, num.years, byrow = TRUE,
             dimnames = list(unique(panel[,unit]), unique(panel[,time])))
  w = apply(W, 1, any)                         # indicator for units that are treated at any time
  T0 = unname(which(apply(W, 2, any))[1]-1)    # last period nobody is treated
  N0 = sum(!w)

  if(! (all(W[!w,] == 0) && all(W[,1:T0] == 0) && all(W[w, (T0+1):ncol(Y)]==1))) {
    stop("The package cannot use this data. Treatment adoption is not simultaneous.")
  }

  unit.order = if(treated.last) { order(W[,T0+1], rownames(Y)) } else { 1:nrow(Y) }
  list(Y = Y[unit.order, ], N0 = N0, T0 = T0, W = W[unit.order, ])
}

#' Get timesteps from panel matrix Y
#'
#' timesteps are stored as colnames(Y), but column names cannot be Date objects.
#' Instead, we use strings. If they are strings convertible to dates, return that
#'
#' @param Y a matrix 
#' @return its column names interpreted as Dates if possible
#' @export
timesteps = function(Y) {
    tryCatch({
	as.Date(colnames(Y))
    }, error = function(e) { colnames(Y) })
}


