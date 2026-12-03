#' Draw streamlines of a two-dimensional vector field
#'
#' Draws streamlines of a planar vector field \eqn{f(x,y)} by integrating
#' forward and backward from a set of starting points. Starting points can be
#' provided as a single integer, a length-2 integer vector, or an \eqn{n \times 2}
#' matrix of coordinates.
#'
#' @param f A vectorized function of the form `f(x,y)` returning an
#'   \eqn{n \times 2} matrix of vector components. Each row must depend only
#'   on the corresponding input coordinates. Non-finite or zero vectors
#'   terminate integration in the corresponding direction.
#' @param xlim Numeric vector of length 2 giving the x-limits of the plot.
#' @param ylim Numeric vector of length 2 giving the y-limits of the plot.
#' @param points Starting points for the streamlines. This can be:
#'   \itemize{
#'     \item a single integer, interpreted as the number of quasi-random starting points;
#'     \item a numeric vector of length 2, interpreted as the numbers of starting
#'       points in x- and y-direction;
#'     \item a numeric matrix with 2 columns, giving explicit starting coordinates.
#'   }
#' @param nsteps Integer giving the number of stored integration points in each
#'   direction, including the starting point.
#' @param arrows Controls where arrows are drawn. This can be:
#'   \itemize{
#'     \item `FALSE`: no arrows are drawn;
#'     \item `TRUE`: one arrow is drawn on every streamline, centered on its
#'       starting point and aligned with the local field direction;
#'     \item an integer vector: arrows are drawn only on the corresponding
#'       streamlines, using the indices of the starting points;
#'     \item a numeric matrix with 2 columns: arrows are drawn at the specified
#'       coordinates, aligned with the local field direction at those points.
#'   }
#' @param arrow.size Length of the arrow shaft as a fraction of
#'   the plot diagonal, independent of the integration step size.
#' @param arrow.type Arrowhead style passed to [shape::Arrows()]. Defaults to
#'   a filled triangle.
#' @param arrow.length Arrowhead length in centimetres.
#' @param arrow.width Arrowhead width in centimetres.
#' @param add Logical; if `FALSE` a new plot is created, otherwise streamlines are
#'   added to the existing plot.
#' @param nplot Maximum number of plotted vertices per integration direction
#'   (including the starting and final valid points). Use `Inf` to plot all
#'   integration points. Does not affect integration or returned coordinates.
#' @param width.power Exponent relating line width to local field magnitude.
#'   Zero (default) gives constant width; negative values emphasize slow flow.
#' @param width.range Two positive limits for the width multiplier relative to
#'   the supplied `lwd` (or `par("lwd")`).
#' @param dt Optional positive time interval between markers. Time is measured
#'   in coordinate units divided by the units of `f`. NULL disables markers.
#' @param marker.cex Size of equal-time dots, relative to the default point size.
#' @param max.markers Maximum number of time markers per direction per path.
#'   If exceeded, markers are truncated and a warning is issued.
#' @param min.sep Minimum approximate separation between different displayed
#'   streamlines, as a fraction of the physical plot diagonal. Zero disables
#'   occupancy clipping. Earlier seeds have priority.
#' @param min.length Minimum displayed arc length as a fraction of the physical
#'   plot diagonal. Shorter paths are omitted.
#' @param ... Further graphical parameters passed to [graphics::lines()] and
#'   [shape::Arrows()]. Graphical parameters are shared by all streamlines.
#'
#' @param batch.size Number of candidate seeds integrated together. With positive
#'   min.sep, occupied seeds are skipped and integration stops at previously
#'   accepted paths. Inf restores full integration before clipping.
#'
#' @details
#' The integration uses a fixed Euler step length based on the plot diagonal,
#' \deqn{d = \sqrt{dx^2 + dy^2} / nsteps,}
#' where `dx = diff(range(xlim))` and `dy = diff(range(ylim))`.
#' Spatial integration uses only the direction of the vector field. Optional
#' widths encode speed relative to the median plotted segment speed. Optional
#' markers integrate time using dt = ds/speed at each Euler step, independently
#' of plotting subsampling. These represent travel times in a frozen field.
#' Forward and backward integration are vectorized together, and terminated
#' paths are excluded from subsequent field evaluations.
#'
#' Plotting vertices are uniformly subsampled along each valid path when
#' necessary, preserving its starting and final valid points. All streamlines
#' are drawn in a single graphics call, separated by missing coordinates,
#' unless variable widths are requested, in which case segments are drawn.
#'
#' Occupancy clipping precedes plotting subsampling. With finite batch.size
#' and positive min.sep, returned integration arrays can be truncated early;
#' skipped seeds retain only their initial coordinates. With batch.size=Inf,
#' the full integration arrays are returned as before. Explicit arrow coordinates are not filtered.
#' If either density-limiting argument is positive, the return list additionally
#' contains `plotted`, `plot.last.forward` and `plot.last.backward`.
#'
#' If `add = FALSE`, a new plot is initialized using [plot()].
#' Arrows are centered on the starting points or on explicitly specified
#' coordinates and aligned with the local field direction.
#'
#' @return
#' Invisibly returns a list with components:
#' \itemize{
#'   \item `forward`: array of forward-integrated coordinates;
#'   \item `backward`: array of backward-integrated coordinates;
#'   \item `start`: matrix of starting coordinates.
#' }
#' The arrays have dimensions `c(number of starting points, 2, nsteps)`.
#' Unused entries after termination are `NA`. When `dt` is supplied,
#' `time.forward` and `time.backward` contain signed elapsed times (matrices
#' with one row per starting point).
#'
#' @examples
#' f = function(x,y) {
#'   vx = -x-y
#'   vy = -y+(x-0.5)
#'   cbind(vx,vy)
#' }
#'
#' streamlines(f, c(-1,1), c(-1,1), 50, 500, col = "#5555ff")
#' streamlines(f, c(-1,1), c(-1,1), 20, 200, arrows = TRUE, add = FALSE,
#'             col = "#5555ff")
#'
#' @export
streamlines = function(f, xlim, ylim, points = 20, nsteps = 100,
                       arrows = FALSE, arrow.size=0.004, add = FALSE,
                       nplot = 200, width.power = 0, width.range = c(0.25,4),
                       dt = NULL, marker.cex = 0.4, max.markers = 1000,
                       min.sep = 0, min.length = 0, ...,
                       arrow.type = "triangle", arrow.length = 0.15,
                       arrow.width = arrow.length/2, batch.size = 32) {

  if (!is.function(f)) stop('"f" must be a function.')
  if (!is.numeric(xlim) || length(xlim)!=2 || any(!is.finite(xlim)) || diff(xlim)<=0)
    stop('"xlim" must contain two increasing finite coordinates.')
  if (!is.numeric(ylim) || length(ylim)!=2 || any(!is.finite(ylim)) || diff(ylim)<=0)
    stop('"ylim" must contain two increasing finite coordinates.')
  if (!is.numeric(nsteps) || length(nsteps)!=1 || !is.finite(nsteps) ||
      nsteps<2 || nsteps!=floor(nsteps) || nsteps>.Machine$integer.max)
    stop('"nsteps" must be a single integer >= 2.')
  if (!is.numeric(nplot) || length(nplot)!=1 || is.na(nplot) ||
      nplot<2 || nplot!=floor(nplot))
    stop('"nplot" must be an integer >= 2 or Inf.')
  if (!is.numeric(arrow.size) || length(arrow.size)!=1 ||
      !is.finite(arrow.size) || arrow.size<0)
    stop('"arrow.size" must be a finite non-negative scalar.')
  if (!is.character(arrow.type) || length(arrow.type)!=1 || is.na(arrow.type))
    stop('"arrow.type" must be a single character string.')
  for (a in list(arrow.length,arrow.width)) {
    if (!is.numeric(a) || length(a)!=1 || !is.finite(a) || a<=0)
      stop('arrow.length and arrow.width must be positive finite scalars.')
  }
  if (!is.numeric(width.power) || length(width.power)!=1 || !is.finite(width.power))
    stop('"width.power" must be a finite scalar.')
  if (!is.numeric(width.range) || length(width.range)!=2 ||
      any(!is.finite(width.range)) || any(width.range<=0) || diff(width.range)<0)
    stop('"width.range" must contain two ordered positive finite values.')
  if (!is.null(dt) && (!is.numeric(dt) || length(dt)!=1 || !is.finite(dt) || dt<=0))
    stop('"dt" must be NULL or a positive finite scalar.')
  if (!is.numeric(marker.cex) || length(marker.cex)!=1 || !is.finite(marker.cex) || marker.cex<=0)
    stop('"marker.cex" must be positive and finite.')
  if (!is.numeric(max.markers) || length(max.markers)!=1 || !is.finite(max.markers) ||
      max.markers<1 || max.markers!=floor(max.markers))
    stop('"max.markers" must be a positive integer.')
  for (a in list(min.sep,min.length)) {
    if (!is.numeric(a) || length(a)!=1 || !is.finite(a) || a<0)
      stop('min.sep and min.length must be finite non-negative scalars.')
  }
  if (!is.numeric(batch.size) || length(batch.size)!=1 || is.na(batch.size) ||
      batch.size<1 || batch.size!=floor(batch.size))
    stop("batch.size must be a positive integer or Inf.")
  timing = !is.null(dt)
  measure = timing || width.power!=0
  nsteps = as.integer(nsteps)

  # Determine starting points
  if (is.numeric(points) && is.null(dim(points)) && length(points)%in%c(1,2)) {
    if (any(!is.finite(points) | points<1 | points!=floor(points)))
      stop('Starting point counts must be positive integers.')
    if (length(points)==1) {
      r = rng(function(x) rep(1,nrow(x)),points,
              min=c(xlim[1],ylim[1]),max=c(xlim[2],ylim[2]),quasi=TRUE)$x
      px = r[,1]
      py = r[,2]
    } else {
      rx = midseq(xlim[1],xlim[2],points[1])
      ry = midseq(ylim[1],ylim[2],points[2])
      grid = expand.grid(rx,ry)
      px = grid[[1]]
      py = grid[[2]]
    }
  } else if (is.numeric(points) && is.matrix(points) && ncol(points)==2) {
    px = points[,1]
    py = points[,2]
  } else {
    stop('unknown format of input argument "points"')
  }

  np = length(px)
  diagonal = sqrt(diff(xlim)^2+diff(ylim)^2)
  d = diagonal/nsteps

  # Normalize valid field vectors only
  velocity = function(x,y, magnitude=FALSE) {
    v = f(x,y)
    if (!is.matrix(v) || !is.numeric(v) || nrow(v)!=length(x) || ncol(v)!=2)
      stop('"f" must return a numeric matrix with one row per point and two columns.')
    good = which(is.finite(v[,1]) & is.finite(v[,2]) & (v[,1]!=0 | v[,2]!=0))
    out = matrix(NA_real_,length(x),2)
    if (length(good)) out[good,] = unitvector(v[good,,drop=FALSE])
    if (magnitude) {
      speed = rep(NA_real_,length(x))
      if (length(good)) {
        scale = pmax(abs(v[good,1]),abs(v[good,2]))
        speed[good] = scale*sqrt((v[good,1]/scale)^2+(v[good,2]/scale)^2)
      }
      return(list(v=out,speed=speed))
    }
    out
  }

  # Integrate both directions simultaneously, keeping only active paths
  p = q = array(NA_real_,c(np,2,nsteps))
  p[,1,1] = q[,1,1] = px
  p[,2,1] = q[,2,1] = py
  pos = cbind(rep(px,2),rep(py,2))
  direction = rep(c(1,-1),each=np)
  last = rep(1L,2*np)

  if (measure) {
    tp = tq = matrix(NA_real_,np,nsteps)
    tp[,1] = tq[,1] = 0
    elapsed = numeric(2*np)
  }

  # Draw plot if requested
  if (!add) plot(NULL,xlab='',ylab='',xlim=xlim,ylim=ylim)

  # Set up the occupancy grid in device coordinates.
  # Finite batches can terminate integration early.
  visible = rep(1L,2*np)
  retained = rep(TRUE,np)
  if (min.sep>0 || min.length>0) {
    usr = par('usr')
    pin = par('pin')
    scale = pin/c(diff(usr[1:2]),diff(usr[3:4]))/sqrt(sum(pin^2))
    origin = usr[c(1,3)]
    if (any(!is.finite(scale)) || any(scale==0) || any(unlist(par('xlog','ylog'))))
      stop('Streamline density limiting requires linear plot axes.')
    extent = pin/sqrt(sum(pin^2))
    if (min.sep>0) {
      cell = min.sep/2
      dims = ceiling(extent/cell)+1
      if (prod(dims)>2e7) stop('min.sep is too small for the occupancy grid.')
      occupied = rep(FALSE,prod(dims))
      offsets = expand.grid(-3:3,-3:3)
      offsets = as.matrix(offsets)
      # Conservative neighbourhood: includes cell quantisation and sampling error.
      offsets = offsets[rowSums(offsets^2)<=16,,drop=FALSE]
    }
    transform = function(a,i,n) {
      sweep(sweep(cbind(a[i,1,seq_len(n)],a[i,2,seq_len(n)]),2,origin,'-'),2,scale,'*')
    }
    # Densify only for occupancy checks, not for drawing or integration.
    samples = function(z) {
      if (nrow(z)<2) return(list(z=z,k=1L))
      delta = z[-1,,drop=FALSE]-z[-nrow(z),,drop=FALSE]
      ns = pmax(1,ceiling(sqrt(rowSums(delta^2))/(cell/2)))
      j = rep(seq_along(ns),ns)
      t = sequence(ns)/ns[j]
      list(z=rbind(z[1,,drop=FALSE],z[j,,drop=FALSE]+delta[j,,drop=FALSE]*t),
           k=c(1L,j+1L))
    }
    cells = function(z) {
      ij = floor(z/cell)+1
      inside = is.finite(ij[,1]) & is.finite(ij[,2]) &
        ij[,1]>=1 & ij[,1]<=dims[1] & ij[,2]>=1 & ij[,2]<=dims[2]
      list(ij=ij,inside=inside,id=ij[inside,1]+(ij[inside,2]-1)*dims[1])
    }
    clip = function(z) {
      if (min.sep==0) return(nrow(z))
      a = samples(z)
      b = cells(a$z)
      hit = which(b$inside)[occupied[b$id]]
      if (!length(hit)) return(nrow(z))
      a$k[hit[1]]-1L
    }
    arclength = function(z) {
      if (nrow(z)<2) return(0)
      sum(sqrt(rowSums((z[-1,,drop=FALSE]-z[-nrow(z),,drop=FALSE])^2)))
    }
  }

  # Test all proposed segments against the occupancy grid of earlier batches.
  early = min.sep>0 && is.finite(batch.size)
  if (early) {
    to.device = function(z) sweep(sweep(z,2,origin,'-'),2,scale,'*')
    point.hit = function(z) {
      b = cells(z)
      hit = rep(FALSE,nrow(z))
      hit[b$inside] = occupied[b$id]
      hit
    }
    segment.hit = function(a,b) {
      a = to.device(a)
      delta = to.device(b)-a
      ns = pmax(1,ceiling(sqrt(rowSums(delta^2))/(cell/2)))
      j = rep(seq_along(ns),ns)
      t = sequence(ns)/ns[j]
      hit = point.hit(a[j,,drop=FALSE]+delta[j,,drop=FALSE]*t)
      tabulate(j[hit],nbins=nrow(a))>0
    }
  }
  bs = if (early) min(batch.size,max(1,np)) else max(1,np)
  for (first in if (np) seq(1,np,by=bs) else integer(0)) {
    ids = seq.int(first,min(np,first+bs-1))
    candidates = ids[is.finite(px[ids]) & is.finite(py[ids])]
    if (early && length(candidates)) {
      hit = point.hit(to.device(cbind(px[candidates],py[candidates])))
      retained[candidates[hit]] = FALSE
      candidates = candidates[!hit]
    }
    active = c(candidates,candidates+np)
    for (i in seq_len(nsteps-1L)) {
      if (!length(active)) break
      v = velocity(pos[active,1],pos[active,2],measure)
      if (measure) {
        speed = v$speed
        v = v$v
      }
      good = which(is.finite(v[,1]) & is.finite(v[,2]))
      if (measure) speed = speed[good]
      active = active[good]
      if (!length(active)) break

      nextpos = pos[active,,drop=FALSE] +
        v[good,,drop=FALSE]*(direction[active]*d)
      good = which(is.finite(nextpos[,1]) & is.finite(nextpos[,2]))
      active = active[good]
      if (!length(active)) break
      nextpos = nextpos[good,,drop=FALSE]
      if (early) {
        keep = which(!segment.hit(pos[active,,drop=FALSE],nextpos))
        active = active[keep]
        nextpos = nextpos[keep,,drop=FALSE]
        good = good[keep]
        if (!length(active)) break
      }
      pos[active,] = nextpos
      last[active] = i+1L

      # Store directly in the two return arrays, avoiding a third full array
      forward = active[active<=np]
      backward = active[active>np]
      if (length(forward)) p[forward,,i+1L] = pos[forward,,drop=FALSE]
      if (length(backward)) q[backward-np,,i+1L] = pos[backward,,drop=FALSE]
      if (measure) {
        elapsed[active] = elapsed[active]+d/speed[good]
        if (length(forward)) tp[forward,i+1L] = elapsed[forward]
        if (length(backward)) tq[backward-np,i+1L] = elapsed[backward]
      }
    }
    visible[c(ids,ids+np)] = last[c(ids,ids+np)]
    if (min.sep>0 || min.length>0) {
      for (i in ids) {
        if (!retained[i] || !is.finite(px[i]) || !is.finite(py[i])) {
          retained[i] = FALSE
          next
        }
        zp = transform(p,i,last[i])
        zq = transform(q,i,last[np+i])
        kp = clip(zp)
        kq = clip(zq)
        if (kp<1 || kq<1) {
          retained[i] = FALSE
          next
        }
        zp = zp[seq_len(kp),,drop=FALSE]
        zq = zq[seq_len(kq),,drop=FALSE]
        len = arclength(zp)+arclength(zq)
        if (len<=0 || len<min.length) {
          retained[i] = FALSE
          next
        }
        visible[c(i,np+i)] = c(kp,kq)
        if (min.sep>0) {
          b = cells(rbind(samples(zp)$z,samples(zq)$z))
          ij = unique(b$ij[b$inside,,drop=FALSE])
          for (j in seq_len(nrow(offsets))) {
            ix = ij[,1]+offsets[j,1]
            iy = ij[,2]+offsets[j,2]
            ok = ix>=1 & ix<=dims[1] & iy>=1 & iy<=dims[2]
            occupied[ix[ok]+(iy[ok]-1)*dims[1]] = TRUE
          }
        }
      }
    }
  }

  # Subsample each valid path, preserving both endpoints
  plotindex = function(n) {
    if (n<=nplot) seq_len(n) else unique(round(seq(1,n,length.out=nplot)))
  }
  coords = vector('list',np)
  times = vector('list',np)
  for (i in which(retained)) {
    kp = plotindex(visible[i])
    kq = rev(plotindex(visible[np+i]))
    coords[[i]] = cbind(c(q[i,1,kq],p[i,1,kp[-1L]],NA_real_),
                        c(q[i,2,kq],p[i,2,kp[-1L]],NA_real_))
    if (measure) times[[i]] = c(-tq[i,kq],tp[i,kp[-1L]],NA_real_)
  }
  if (any(retained)) {
    xy = do.call(rbind,coords)
    if (width.power==0) {
      graphics::lines(xy[,1],xy[,2],...)
    } else {
      tt = unlist(times,use.names=FALSE)
      ds = sqrt(rowSums((xy[-1,,drop=FALSE]-xy[-nrow(xy),,drop=FALSE])^2))
      speed = ds/diff(tt)
      k = which(is.finite(speed) & speed>0)
      if (length(k)) {
        ref = stats::median(speed[k])
        mult = pmin(width.range[2],pmax(width.range[1],(speed[k]/ref)^width.power))
        args = list(...)
        lwd = if (is.null(args$lwd)) par('lwd') else args$lwd
        args$lwd = lwd*mult
        do.call(graphics::segments,c(list(x0=xy[k,1],y0=xy[k,2],
                                         x1=xy[k+1L,1],y1=xy[k+1L,2]),args))
      }
    }
  }

  # Equal-time markers interpolated on the full-resolution paths
  if (timing && any(retained)) {
    dots = vector('list',2*np)
    truncated = FALSE
    for (j in seq_len(2*np)) {
      i = if (j<=np) j else j-np
      if (!retained[i]) next
      k = seq_len(visible[j])
      t = if (j<=np) tp[i,k] else tq[i,k]
      a = if (j<=np) p else q
      valid = which(is.finite(t) & !duplicated(t))
      if (length(valid)<2) next
      t = t[valid]
      k = k[valid]
      n = floor(t[length(t)]/dt)
      if (n>max.markers) truncated = TRUE
      n = min(n,max.markers)
      if (n<1) next
      at = seq_len(n)*dt
      dots[[j]] = cbind(stats::approx(t,a[i,1,k],xout=at)$y,
                        stats::approx(t,a[i,2,k],xout=at)$y)
    }
    xy = rbind(cbind(px[retained],py[retained]),do.call(rbind,dots))
    args = list(...)
    graphics::points(xy[,1],xy[,2],pch=16,cex=marker.cex,
                     col=if (is.null(args$col)) par('col') else args$col)
    if (truncated) warning('Equal-time markers truncated at max.markers per direction.')
  }

  # Draw all arrows in one graphics call
  if (!identical(arrows,FALSE)) {
    if (identical(arrows,TRUE)) {
      ax = px[retained]
      ay = py[retained]
    } else if (is.numeric(arrows) && is.null(dim(arrows))) {
      ii = unique(as.integer(arrows))
      ii = ii[is.finite(ii) & ii>=1 & ii<=np]
      ii = ii[retained[ii]]
      ax = px[ii]
      ay = py[ii]
    } else if (is.numeric(arrows) && is.matrix(arrows) && ncol(arrows)==2) {
      ax = arrows[,1]
      ay = arrows[,2]
    } else {
      stop('"arrows" must be FALSE, TRUE, an integer vector, or an n-by-2 matrix.')
    }

    good = which(is.finite(ax) & is.finite(ay))
    if (length(good) && arrow.size>0) {
      ax = ax[good]
      ay = ay[good]
      v = velocity(ax,ay)
      good = which(is.finite(v[,1]) & is.finite(v[,2]))
      if (length(good)) {
        len = arrow.size*diagonal
        ax = ax[good]
        ay = ay[good]
        dx = 0.5*len*v[good,1]
        dy = 0.5*len*v[good,2]
        if (!requireNamespace('shape',quietly=TRUE))
          stop('The shape package is required to draw arrows.')
        args = list(...)
        acol = if (is.null(args$col)) par('col') else args$col
        alwd = if (is.null(args$lwd)) par('lwd') else args$lwd
        if (identical(arrow.type,'simple')) {
          graphics::arrows(ax-dx,ay-dy,ax+dx,ay+dy,
                           length=arrow.length/2.54,col=acol,lwd=alwd)
        } else {
          shape::Arrows(ax-dx,ay-dy,ax+dx,ay+dy,
                      arr.type=arrow.type,arr.length=arrow.length,
                      arr.width=arrow.width,arr.adj=0.5,
                      arr.col=acol,arr.lwd=alwd,
                      col=acol,lwd=alwd)
        }
      }
    }
  }

  out = list(forward=p,backward=q,start=cbind(x=px,y=py))
  if (min.sep>0 || min.length>0) {
    out$plotted = retained
    out$plot.last.forward = ifelse(retained,visible[seq_len(np)],0L)
    out$plot.last.backward = ifelse(retained,visible[np+seq_len(np)],0L)
  }
  if (timing) {
    out$time.forward = tp
    out$time.backward = -tq
  }
  invisible(out)
}
