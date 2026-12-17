#' Multi-dimensional adaptive kernel density estimation and transport analysis
#'
#' Produces a two-dimensional kernel density estimate on a regular grid from a D-dimensional (D >= 2) point set, optionally including weighted scalar fields or velocity-dependent transport fields and coherence diagnostics.
#'
#' @importFrom pracma meshgrid
#' @importFrom Rcpp sourceCpp
#' @importFrom RcppParallel RcppParallelLibs
#' @importFrom graphics rasterImage text par
#' @importFrom stats setNames
#'
#' @param x N-by-D matrix of particle coordinates (D >= 2). The density and transport fields are evaluated in the plane of the first two coordinates. Higher-dimensional coordinates are used for bandwidth estimation by the knn algorithm. A numeric vector is also accepted for backward compatibility.
#' @param w optional N-element vector of non-negative particle weights. If NULL, all particles have unit weight.
#' @param n number of pixels along the x-axis (default 300 if neither n nor dx is supplied).
#' @param xlim 2-element vector specifying the x-range.
#' @param ylim 2-element vector specifying the y-range; if needed, this range is slightly adjusted to allow for an integer number of pixels.
#' @param smoothing positive multiplicative factor applied to the Gaussian bandwidths before bandwidth limits and discretisation; 0.5 and 2 halve and double the reference bandwidths, respectively.
#' @param sigma optional N-element vector specifying the Gaussian smoothing bandwidth of each particle individually in coordinate units; only used by the manual algorithm.
#' @param sigma.min minimum Gaussian smoothing bandwidth in coordinate units.
#' @param sigma.max maximum Gaussian smoothing bandwidth in coordinate units.
#' @param reflect vector of strings c('left','right','bottom','top') specifying the edges where particles should be reflected to prevent density from leaking outside the window.
#' @param algorithm integer value or character string specifying the smoothing algorithm:
#' \itemize{
#'   \item \code{"histogram"} (0): No smoothing; direct particle binning onto the pixel grid.
#'   \item \code{"gaussian"} (1): Fixed smoothing based on the global 2D effective particle density; a spatially constant Gaussian bandwidth.
#'   \item \code{"local"} (2): Adaptive smoothing based on 2D single-pixel density; an ultra-fast approximation when many particles occupy each pixel in the regions of interest.
#'   \item \code{"regional"} (3): Adaptive smoothing based on 2D neighbourhood density (expanding square neighbourhoods); robust to low pixel occupancy and largely independent of grid resolution.
#'   \item \code{"knn"} (4): Adaptive smoothing based on N-dimensional neighbourhood density (nearest-neighbour distances); largely independent of grid resolution and able to account for structure in higher-dimensional coordinate space.
#'   \item \code{"manual"} (5): Custom particle-dependent smoothing with Gaussian bandwidths specified by \code{sigma}.
#' }
#' @param probability logical flag. If TRUE, the output density field is normalized such that \code{sum(field)*dpixel^2=1}. If FALSE (default), \code{sum(field)*dpixel^2} equals the effective number of particles (or effective mass, if weights are given) within the output window, including particle fractions smoothed into the window and excluding particle fractions smoothed out of it. Transport fields use the same normalization as the full density field.
#' @param neff Target neighbourhood population (including the source particle) for gaussian, local, regional and knn. Default: \code{1+min(N-1,max(2,round(log10(N+1))))}, where N is the cropped particle count. Gaussian, local and regional use effective weighted counts; knn uses ordinary counts, rounding the target to an integer and clipping the other-neighbour rank to the available sample. Must be finite and at least one. Regional uses the maximum bandwidth if the target is not reached.
#' @param dx optional pixel width in coordinate units. Mutually exclusive with \code{n}. Upper grid edges are extended if necessary to preserve \code{dx} exactly.
#' @param method character string specifying the convolution backend:
#' \itemize{
#'   \item \code{"auto"}: automatically selects a computationally efficient backend based on heuristic cost estimates, including sparse kernel stamping and separable Gaussian convolution for local and regional where appropriate.
#'   \item \code{"direct"}: uses direct spatial convolution.
#'   \item \code{"fft"}: uses Fourier-based convolution via EBImage.
#' }
#' The backends use the same normalized discrete kernels, with Gaussian kernels truncated at approximately three standard deviations and zero exterior boundary conditions.
#' @param v optional numeric N-vector of scalar values or N-by-2 matrix of projected velocity vectors, aligned with the rows of \code{x}. Nonfinite scalar values or velocity pairs are excluded from moment estimation but not from density or bandwidth estimation. If NULL, no moment fields are calculated.
#' @param vmask optional logical N-element vector selecting particles for additional masked scalar or transport fields. Requires \code{v}. TRUE includes a particle and FALSE excludes it. Missing values are not allowed. Masked estimates use the same smoothing kernels, bandwidths and probability normalization as the corresponding unmasked estimates.
#' @param nthreads non-negative integer specifying the maximum number of threads for density binning, nearest-neighbour searches, adaptive bandwidth searches and kernel stamping (including separable convolution). The default of 0 selects the available concurrency reported by RcppParallel; 1 uses serial execution. Density binning may run serially depending on the sample size, grid size, weights and particle distribution. Actual concurrency may be lower than requested.
#' @param sub Positive integer specifying the resolution of the logarithmic bandwidth discretization used by the local, regional, knn and manual algorithms. Consecutive Gaussian kernel bandwidths are spaced by a constant factor \eqn{\sigma_{i+1}/\sigma_i=2^{1/\mathrm{sub}}}{2^(1/sub)}. The default of 2 corresponds to a bandwidth spacing of approximately 41\%. Smaller values can modestly reduce computation time at the expense of accuracy and may introduce artificial structures in the smoothed fields. Larger values improve accuracy at an increased computational cost. This argument has no effect on the histogram and gaussian algorithms. Zero bandwidths use an identity kernel; bandwidth limits may truncate the logarithmic sequence.
#'
#' @details
#'
#' \strong{Kernel density estimation}
#'
#' Let \eqn{\mathbf{x}_i}{x_i} denote the projected position of particle i, \eqn{w_i}{w_i} its weight, and \eqn{K_i(\mathbf{x})}{K_i(x)} its normalized discrete smoothing kernel evaluated at grid position \eqn{\mathbf{x}}{x}. The estimated surface density, returned as \code{field}, is
#'
#' \deqn{\rho_{\rm all}(\mathbf{x})=\sum_i w_i K_i(\mathbf{x}).}{rho_all(x) = sum_i w_i K_i(x).}
#'
#' The kernels include the inverse pixel area, such that the integral of the density has units of particle weight. For an ideal continuous two-dimensional Gaussian kernel with standard deviation \eqn{\sigma_i}{sigma_i},
#'
#' \deqn{K_i(\mathbf{x})=\frac{1}{2\pi\sigma_i^2}\exp\left(-\frac{|\mathbf{x}-\mathbf{x}_i|^2}{2\sigma_i^2}\right).}{K_i(x) = exp(-|x-x_i|^2/(2*sigma_i^2))/(2*pi*sigma_i^2).}
#'
#' In practice, the kernels are discretized, truncated and normalized on the pixel grid. Depending on the algorithm, particles are assigned individual bandwidths or share bandwidths associated with their grid pixels.
#'
#' \strong{Bandwidth estimation}
#'
#' For weighted particles, the effective particle count within a neighbourhood is defined as
#'
#' \deqn{N_{\rm eff}=\frac{(\sum_i w_i)^2}{\sum_i w_i^2}.}{N_eff = sum(w)^2/sum(w^2).}
#'
#' This quantity equals the ordinary particle count for equal weights and decreases with increasing inequality of the weights. It is invariant under a common rescaling of all weights.
#'
#' Grid-based transport (histogram, gaussian, local and regional) bins bounded chunks
#' of the input before smoothing. No particle-length matrix of transport moments is constructed.
#' Gaussian, local and regional estimate bandwidths using only the first two coordinates; knn uses all input dimensions. All algorithms return a two-dimensional density field.
#'
#' Gaussian, local and regional share a common smoothing principle: the bandwidth is proportional to the radius of a circle containing the target effective population at the estimated surface density. They differ in the spatial scale on which that density is estimated.
#'
#' The gaussian algorithm uses the global effective particle count within the padded computational window (including particles outside the output window that can contribute to it). For window area A, target population N_star and smoothing factor s, the constant bandwidth before clipping is
#'
#' \deqn{\sigma=3.5s\sqrt{A N_\star/(\pi N_{\rm eff})}.}{sigma = 3.5*s*sqrt(A*N_star/(pi*N_eff)).}
#'
#' This bandwidth is largely independent of pixel resolution but depends on the chosen spatial limits. For a uniform, well-sampled distribution it agrees with the continuous-density limit of local and regional.
#'
#' The local algorithm assumes uniform surface density within each occupied pixel of width Delta and estimates the bandwidth for target population N_star as
#'
#' \deqn{\sigma=3.5s\Delta\sqrt{N_\star/(\pi N_{\rm eff})}.}{sigma = 3.5*s*Delta*sqrt(N_star/(pi*N_eff)).}
#'
#' Local is particularly fast but becomes resolution dependent when occupied pixels contain only one or a few particles.
#'
#' The regional algorithm instead evaluates the effective particle count within centred square neighbourhoods of increasing half-width r,
#'
#' \deqn{N_{\rm eff}(r)=\frac{M(r)^2}{Q(r)},\qquad M(r)=\sum_{i\in S(r)}w_i,\qquad Q(r)=\sum_{i\in S(r)}w_i^2,}{N_eff(r) = M(r)^2/Q(r), where M(r) = sum(w) and Q(r) = sum(w^2) within the square.}
#'
#' where \eqn{S(r)}{S(r)} denotes the square neighbourhood of half-width r. The neighbourhood size is increased until the target effective particle count is reached. The sums are evaluated efficiently using summed-area tables.
#'
#' The equivalent circular radius is
#'
#' \deqn{r_{\rm circ}=\frac{2r}{\sqrt{\pi}},}{r_circ = 2*r/sqrt(pi),}
#'
#' and the corresponding Gaussian bandwidth, before clipping and discretization, is
#'
#' \deqn{\sigma=3.5\,s\,r_{\rm circ}=\frac{7sr}{\sqrt{\pi}},}{sigma = 3.5*s*r_circ = 7*s*r/sqrt(pi),}
#'
#' where s is the smoothing parameter. This prescription approximates the two-dimensional knn bandwidth estimation while avoiding an explicit nearest-neighbour search.
#'
#' The knn algorithm uses the distance to the kth other particle, with k determined by neff minus one. The existing bandwidth multipliers are 3.5 in two dimensions and 1.6 in higher dimensions. Weights do not affect the neighbour rank.
#'
#' \strong{Scalar moments}
#'
#' If \code{v} is an N-vector, the same kernels as for the full density are used to estimate
#' the scalar moments over particles with finite values:
#'
#' \deqn{\rho=\sum_i w_i K_i,\qquad J=\sum_i w_i K_i v_i,\qquad E=\sum_i w_i K_i v_i^2.}{rho = sum(w*K), J = sum(w*K*v), E = sum(w*K*v^2).}
#'
#' The weighted mean and population standard deviation are
#'
#' \deqn{u=J/\rho,\qquad \sigma_v=\sqrt{E/\rho-u^2}.}{u = J/rho, u.sd = sqrt(E/rho-u^2).}
#'
#' Masking, probability normalization and the effective bandwidth and particle number
#' diagnostics apply as for vector transport. Scalar values are unchanged by reflection.
#'
#' \strong{Transport moments}
#'
#' If projected velocity vectors \eqn{\mathbf{v}_i}{v_i} are supplied, the same smoothing kernels are used to estimate the following transport moments at each grid position:
#'
#' \deqn{\rho=\sum_i w_i K_i}{rho = sum_i w_i K_i}
#'
#' \deqn{\mathbf{J}=\sum_i w_i K_i\mathbf{v}_i}{J = sum_i w_i K_i v_i}
#'
#' \deqn{J_{\rm gross}=\sum_i w_i K_i|\mathbf{v}_i|}{Jgross = sum_i w_i K_i |v_i|}
#'
#' \deqn{\mathbf{D}=\sum_i w_i K_i\widehat{\mathbf{v}}_i}{D = sum_i w_i K_i vhat_i}
#'
#' \deqn{E=\sum_i w_i K_i|\mathbf{v}_i|^2}{E = sum_i w_i K_i |v_i|^2}
#'
#' Here, rho is the transport density, J is the net flux vector, Jgross is the gross scalar flux, D is the directional density vector, and E is the density-weighted second moment of speed. The directional unit vector is defined as
#'
#' \deqn{\widehat{\mathbf{v}}_i=\frac{\mathbf{v}_i}{|\mathbf{v}_i|}}{vhat_i = v_i/|v_i|}
#'
#' for nonzero velocities and as the zero vector otherwise.
#'
#' The sums extend only over particles with finite velocity pairs. Hence, the transport density equals the full density if all velocities are finite. Particles with nonfinite velocities still contribute to the full density field and bandwidth estimation.
#'
#' If the particle weights have units W, the coordinates have units L and the velocities have units V, then rho and D have units W/L^2, J and Jgross have units W*V/L^2, and E has units W*V^2/L^2. Under probability normalization, the weight unit cancels.
#'
#' \strong{Mean velocity and directional fields}
#'
#' The density-weighted mean velocity and mean directional vector are
#'
#' \deqn{\mathbf{u}=\frac{\mathbf{J}}{\rho},\qquad \mathbf{u}_{\rm dir}=\frac{\mathbf{D}}{\rho}.}{u = J/rho, u_dir = D/rho.}
#'
#' Their Cartesian components are returned as \code{ux}, \code{uy}, \code{ux.dir} and \code{uy.dir}, respectively. The mean velocity has the same units as the input velocities. The mean directional vector is dimensionless and need not have unit length.
#'
#' The scalar fields \code{net.flux}, \code{gross.flux} and \code{directed.density} are defined as
#'
#' \deqn{F_{\rm net}=|\mathbf{J}|,\qquad F_{\rm gross}=J_{\rm gross},\qquad \rho_{\rm dir}=|\mathbf{D}|.}{net.flux = |J|, gross.flux = Jgross, directed.density = |D|.}
#'
#' The net flux measures the magnitude of the vector sum of individual flux contributions, whereas the gross flux measures the sum of their magnitudes. The directed density measures the magnitude of the weighted sum of individual unit velocity vectors, independently of their speeds.
#'
#' \strong{Transport coherence}
#'
#' Three complementary dimensionless coherence measures are returned.
#'
#' The directional flux coherence is
#'
#' \deqn{C_{\rm dir}=\frac{|\mathbf{J}|}{J_{\rm gross}}.}{Cdir = |J|/Jgross.}
#'
#' This quantity measures the directional coherence of the flux. It equals unity when all contributing nonzero velocities point in the same direction and vanishes when their fluxes cancel. It is invariant under a common positive rescaling of all velocities, but depends on their relative magnitudes.
#'
#' The speed coherence is
#'
#' \deqn{C_{\rm norm}=\frac{J_{\rm gross}}{\sqrt{\rho E}}=\frac{\langle|\mathbf{v}|\rangle}{\sqrt{\langle|\mathbf{v}|^2\rangle}}.}{Cnorm = Jgross/sqrt(rho*E) = mean(speed)/rms(speed).}
#'
#' Here, the angle brackets denote averages weighted by the local particle kernel contributions. This quantity measures the uniformity of velocity magnitudes, independently of their directions. It equals unity when all contributing particles have the same nonzero speed and decreases with increasing relative speed dispersion.
#'
#' Equivalently, the speed coherence can be expressed in terms of the coefficient of variation of the speed,
#'
#' \deqn{C_{\rm norm}=\left(1+\frac{{\rm Var}(|\mathbf{v}|)}{\langle|\mathbf{v}|\rangle^2}\right)^{-1/2}.}{Cnorm = 1/sqrt(1+var(speed)/mean(speed)^2).}
#'
#' The combined transport coherence is
#'
#' \deqn{C=C_{\rm dir}C_{\rm norm}=\frac{|\mathbf{J}|}{\sqrt{\rho E}}=\frac{|\langle\mathbf{v}\rangle|}{\sqrt{\langle|\mathbf{v}|^2\rangle}}.}{C = Cdir*Cnorm = |J|/sqrt(rho*E) = |mean(v)|/rms(speed).}
#'
#' This quantity combines directional and speed coherence. It equals unity when all contributing particles have identical nonzero velocity vectors and vanishes when their fluxes cancel, provided the root-mean-square speed is nonzero.
#'
#' All three coherence measures lie between zero and one wherever defined.
#'
#' \strong{Velocity alignment}
#'
#' The alignment between the net flux vector and the directional density vector is quantified by
#'
#' \deqn{A=\frac{\mathbf{J}\cdot\mathbf{D}}{|\mathbf{J}||\mathbf{D}|}.}{A = dot(J,D)/(|J|*|D|).}
#'
#' This dimensionless quantity lies between -1 and 1. It is the cosine of the angle between the speed-weighted and speed-independent mean directions. Positive values indicate alignment, zero indicates orthogonality, and negative values indicate opposing directions.
#'
#' In particular, negative alignment can occur when a small number of fast particles dominate the net flux while a larger weighted population of slower particles moves in the opposite direction. The alignment is undefined if either vector has zero magnitude.
#'
#' \strong{Effective smoothing bandwidth}
#'
#' The local effective smoothing bandwidth, returned as \code{sigma.eff}, is the density-weighted root-mean-square of the applied Gaussian bandwidths:
#'
#' \deqn{\sigma_{\rm eff}=\sqrt{\frac{\sum_i w_i K_i\sigma_i^2}{\rho}}.}{sigma.eff = sqrt(sum_i w_i K_i sigma_i^2/rho).}
#'
#' This quantity characterizes the local smoothing scale of the transport estimate and is expressed in coordinate units rather than pixels. It accounts for the contributions of particles with different applied bandwidths to the same grid position.
#'
#' \strong{Effective particle number}
#'
#' The local effective number of particles contributing to the transport estimate, returned as \code{neff}, is
#'
#' \deqn{N_{\rm eff}=\frac{\rho^2}{\sum_i w_i^2 K_i^2}=\frac{(\sum_i w_i K_i)^2}{\sum_i(w_i K_i)^2}.}{neff = sum(w*K)^2/sum((w*K)^2).}
#'
#' This quantity accounts for both unequal particle weights and unequal kernel contributions. It equals the ordinary particle count when all contributing particles have identical nonzero weighted kernel contributions. It approaches unity when a single particle dominates the local estimate.
#'
#' The effective particle number is invariant under a common rescaling of the particle weights and under probability normalization. Reflected particle images are counted as separate contributions.
#'
#' Note that this output diagnostic differs from the input parameter \code{neff}, which specifies the target effective particle count for bandwidth estimation.
#'
#' \strong{Masked transport}
#'
#' If \code{vmask} is supplied, an additional set of transport fields is calculated by restricting the transport sums to selected particles. Equivalently, each particle weight in the transport equations is replaced by
#'
#' \deqn{w_i^{\rm masked}=m_i w_i,}{w_masked_i = m_i*w_i,}
#'
#' where \eqn{m_i}{m_i} is one for selected particles and zero otherwise.
#'
#' The smoothing kernels, bandwidths and probability normalization are determined from the full particle population and remain unchanged by the mask. Consequently, the full and masked extensive transport moments can be compared directly. For complementary masks, the corresponding extensive moments add up to the full transport moments.
#'
#' The intensive diagnostics of masked transport, including mean velocities, coherence, alignment, effective bandwidth and effective particle number, are calculated from the masked moments rather than from the full moments.
#'
#' \strong{Probability normalization}
#'
#' If \code{probability=TRUE}, the normalization factor is the integral of the full density over the output grid,
#'
#' \deqn{Z=\Delta^2\sum_{\rm pixels}\rho_{\rm all},}{Z = dpixel^2*sum(field),}
#'
#' where \eqn{\Delta}{dpixel} is the pixel width and the sum is evaluated before normalization.
#'
#' The full density and all extensive transport moments are divided by Z, such that
#'
#' \deqn{\Delta^2\sum_{\rm pixels}\rho_{\rm all}^{\rm normalized}=1.}{dpixel^2*sum(field) = 1.}
#'
#' The same normalization factor is used for full and masked transport. In particular, neither transport density nor masked transport density is independently normalized to unity.
#'
#' All intensive quantities, including mean velocities, coherence, alignment, effective bandwidth and effective particle number, are invariant under this normalization.
#'
#' \strong{Boundary conditions and undefined quantities}
#'
#' By default, convolution uses zero exterior boundary conditions. Particles and particle fractions outside the output window can contribute to the density inside the window through their smoothing kernels.
#'
#' Reflection at a specified grid boundary mirrors the particle positions and reverses the normal component of the corresponding velocity vectors. The tangential velocity component remains unchanged. This treatment applies consistently to the net flux and directional density vectors.
#'
#' Ratios are returned as NA where the transport density is numerically negligible or where the corresponding diagnostic is otherwise undefined, for example directional flux coherence in the absence of gross flux or alignment in the absence of a well-defined mean direction.
#'
#' @return Returns a list containing the following items:
#' \itemize{
#'   \item \code{field}: nx-by-ny matrix of the full smoothed density field.
#'   \item \code{x}: nx-element vector of cell-centre x-coordinates.
#'   \item \code{y}: ny-element vector of cell-centre y-coordinates.
#'   \item \code{xbreak}: (nx+1)-element vector of cell-edge x-coordinates.
#'   \item \code{ybreak}: (ny+1)-element vector of cell-edge y-coordinates.
#'   \item \code{dpixel}: pixel width along both coordinate axes.
#'   \item \code{algorithm}: name of the smoothing algorithm used.
#' }
#'
#' If \code{v} is an N-vector, the additional list item \code{scalar}
#' contains the following nx-by-ny matrices:
#' \itemize{
#'   \item \code{rho}: scalar density, including only particles with finite scalar values.
#'   \item \code{J}: first moment density of the scalar values.
#'   \item \code{u}: density-weighted mean of the scalar values.
#'   \item \code{E}: second moment density of the scalar values.
#'   \item \code{u.sd}: density-weighted population standard deviation of the scalar values.
#'   \item \code{sigma.eff}: local effective RMS smoothing bandwidth in coordinate units.
#'   \item \code{neff}: local effective number of particles contributing to the scalar estimate.
#' }
#'
#' If \code{v} is an N-by-2 matrix, the additional list item \code{transport} contains the following fields:
#' \itemize{
#'   \item \code{rho}: transport density, including only particles with finite velocity pairs.
#'   \item \code{J}: net flux vector.
#'   \item \code{Jgross}: gross scalar flux.
#'   \item \code{D}: directional density vector.
#'   \item \code{E}: second moment density of speed.
#'   \item \code{ux}, \code{uy}: Cartesian components of the density-weighted mean velocity.
#'   \item \code{ux.dir}, \code{uy.dir}: Cartesian components of the density-weighted mean directional vector.
#'   \item \code{net.flux}: magnitude of the net flux vector J.
#'   \item \code{gross.flux}: gross scalar flux, identical to Jgross.
#'   \item \code{directed.density}: magnitude of the directional density vector D.
#'   \item \code{Cdir}: directional flux coherence, between zero and one.
#'   \item \code{Cnorm}: speed coherence, between zero and one.
#'   \item \code{C}: combined transport coherence, between zero and one.
#'   \item \code{A}: alignment between the net flux and directional density vectors, between -1 and 1.
#'   \item \code{sigma.eff}: local effective RMS smoothing bandwidth in coordinate units.
#'   \item \code{neff}: local effective number of particles contributing to the transport estimate.
#' }
#'
#' In vector mode, all transport fields are nx-by-ny matrices, except \code{J} and \code{D}, which are nx-by-ny-by-2 arrays with the Cartesian vector components along the third dimension.
#'
#' If \code{vmask} is supplied, the additional list item \code{scalarmasked} (scalar mode) or \code{transportmasked} (vector mode) has the same structure as \code{scalar} or \code{transport}, respectively, but describes only the selected particles.
#'
#' The densities \code{scalar$rho} and \code{transport$rho} differ from
#' \code{field} only in that they exclude particles with nonfinite scalar
#' values or velocity components, respectively. All densities use the same
#' smoothing kernels, bandwidths and probability normalization, determined
#' from the full particle population. If all values of \code{v} are finite,
#' these densities equal \code{field} up to numerical precision.
#'
#' @author Danail Obreschkow
#'
#' @seealso \code{\link{griddata}}
#'
#' @examples
#'
#' # Mock sample of n d-dimensional points from a line, a square and a Gaussian distribution
#' d = 3 # number of dimensions of mock point set; try different values 2, 3, 4, ...
#' n = 1e4 # number of particles per component
#' set.seed(1)
#' x = rbind(cbind(array(rep(runif(n,-1,1),2),c(n,2)),array(0,c(n,d-2))),
#'           cbind(array(runif(2*n),c(n,2)),array(0,c(n,d-2))),
#'           array(rnorm(d*n),c(n,d)))
#'
#' # Grid total projected probability density
#' npixels = 500 # number of pixels along a grid side
#' q = midseq(-3,3,npixels)
#' finput = outer(dnorm(q),dnorm(q),'*')/3+outer(dunif(q),dunif(q),'*')/3
#' q = seq(round(npixels/3),round(npixels*2/3))
#' finput[q+npixels*(q-1)] = finput[q+npixels*(q-1)]+(npixels/6)^2/length(q)/3
#'
#' # Recover 2D projected probability density from 3D point sample using different methods
#' f0 = kde2(x,n=npixels,xlim=c(-3,3),ylim=c(-3,3),algorithm=0,
#'           probability=TRUE)$field
#' f1 = kde2(x,n=npixels,xlim=c(-3,3),ylim=c(-3,3),algorithm=1,
#'           probability=TRUE)$field
#' f2 = kde2(x,n=npixels,xlim=c(-3,3),ylim=c(-3,3),algorithm=2,
#'           probability=TRUE)$field
#' f3 = kde2(x,n=npixels,xlim=c(-3,3),ylim=c(-3,3),algorithm=3,
#'           probability=TRUE)$field
#' f4 = kde2(x,n=npixels,xlim=c(-3,3),ylim=c(-3,3),algorithm=4,
#'           probability=TRUE)$field
#'
#' # Plot the 2D fields
#' img = function(f,x,y,title) {
#'   graphics::rasterImage(rasterflip(lim(f)^0.3),x,y,x+0.99,y+0.99)
#'   graphics::text(x+0.05,y+0.9,title,col='orange',pos=4)
#' }
#' oldpar = graphics::par(mar=rep(0.1,4))
#' nplot(c(0,3),c(0,2),asp=1)
#' img(finput,0,1,'Input pdf')
#' img(f0,1,1,'Random sample ("histogram")')
#' img(f1,2,1,'Recovered pdf ("gaussian")')
#' img(f2,0,0,'Recovered pdf ("local")')
#' img(f3,1,0,'Recovered pdf ("regional")')
#' img(f4,2,0,'Recovered pdf ("knn")')
#' graphics::par(oldpar)
#'
#' # Scalar example: weighted mean and dispersion of a particle property
#' set.seed(1)
#' x = matrix(rnorm(2e4),ncol=2)
#' g = kde2(x,n=100,algorithm='regional',v=x[,1]+rnorm(nrow(x)))
#' graphics::image(g$x,g$y,g$scalar$u,asp=1,main='Mean scalar value')
#'
#' # Transport example: rotating particle distribution
#' set.seed(1)
#' x = matrix(rnorm(2e4),ncol=2)
#' v = cbind(-x[,2],x[,1])
#'
#' # Estimate density and transport fields, including masked transport
#' g = kde2(x,n=100,xlim=c(-3,3),ylim=c(-3,3),algorithm='local',
#'          v=v,vmask=x[,1]>0)
#'
#' # Display density, mean velocity field and coherence diagnostics
#' oldpar = graphics::par(mfrow=c(2,2),mar=c(4,4,3,1))
#' graphics::image(g$x,g$y,g$field,asp=1,xlab='x',ylab='y',main='Density')
#' i = seq(5,length(g$x),by=10)
#' j = seq(5,length(g$y),by=10)
#' xx = rep(g$x[i],times=length(j))
#' yy = rep(g$y[j],each=length(i))
#' graphics::arrows(xx,yy,xx+0.15*as.vector(g$transport$ux[i,j]),
#'                  yy+0.15*as.vector(g$transport$uy[i,j]),length=0.04)
#' graphics::image(g$x,g$y,g$transport$Cdir,zlim=c(0,1),asp=1,
#'                 xlab='x',ylab='y',main='Directional coherence')
#' graphics::image(g$x,g$y,g$transport$Cnorm,zlim=c(0,1),asp=1,
#'                 xlab='x',ylab='y',main='Speed coherence')
#' graphics::image(g$x,g$y,g$transportmasked$rho,asp=1,
#'                 xlab='x',ylab='y',main='Masked transport density')
#' graphics::par(oldpar)
#'
#' @export
kde2 = function(x, w=NULL, n=NULL, xlim=NULL, ylim=NULL,
                smoothing = 1, sigma=NULL, sigma.min=0, sigma.max=Inf,
                reflect='', algorithm='local', probability=FALSE, neff=NULL, dx=NULL, method="auto", v=NULL, vmask=NULL, nthreads=0L, sub=2L) {

  if (length(nthreads)!=1L || !is.numeric(nthreads) || !is.finite(nthreads) || nthreads<0 || nthreads>.Machine$integer.max || nthreads!=floor(nthreads)) stop("nthreads must be a non-negative integer.")
  nthreads = as.integer(nthreads)
  if (nthreads==0L) nthreads = as.integer(RcppParallel::defaultNumThreads())
  method = match.arg(method,c("auto","direct","fft"))
  if (!is.null(n) && !is.null(dx)) stop("Specify either n or dx, not both.")

  # handle inputs
  if (is.null(dim(x)) || length(dim(x))!=2 || dim(x)[2]<2) stop('x must be a vector or a N-by-D matrix with D>=2.')
  npoints.all = dim(x)[1]
  transport = !is.null(v)
  scalar = transport && is.null(dim(v))
  if (transport && (!is.numeric(v) || (scalar && length(v)!=npoints.all) || (!scalar && (!is.matrix(v) || nrow(v)!=npoints.all || ncol(v)!=2)))) stop('v must be a numeric N-vector or N-by-2 matrix aligned with x.')
  masked = !is.null(vmask)
  if (masked && (!transport || !is.logical(vmask) || !is.null(dim(vmask)) || length(vmask)!=npoints.all || anyNA(vmask))) stop("vmask requires v and must be a logical N-vector without NA.")
  # A single manual bandwidth remains constant after cropping.
  fixed.manual = !transport && length(sigma)==1 && is.numeric(sigma) &&
    !is.object(sigma) && is.null(dim(sigma)) &&
    (identical(algorithm,"manual") || identical(algorithm,5L) || identical(algorithm,5))
  if (!is.null(sigma) && !fixed.manual) {
    if (length(sigma)==1) sigma=rep(sigma,npoints.all)
    if (length(sigma)!=npoints.all) stop('sigma must be a vector with the same number of elements as rows in x')
  }
  if (!is.null(w)) {
    if (length(w) == 1) {
      w = as.vector(unlist(w))
      if (length(w) == 1) {
        w = rep(w, npoints.all)
      } else if (!is.vector(w)) {
        stop('If given, w must be a number or a vector.')
      }
    } else {
      if (is.array(w)) w = as.vector(w)
      if (!is.vector(w)) stop('If given, w must be a vector.')
      if (length(w) != npoints.all) stop('If given, w must be a N-vector.')
    }
    # Histograms need validation only, without a serial min/max reduction.
    histogram = identical(algorithm,"histogram") || identical(algorithm,0) || identical(algorithm,0L)
    if (!transport && is.double(w) && length(w)>0 &&
        !is.null(bounds <- kde2WeightRange(w,histogram))) {
      negative = FALSE
    } else if (length(w)>1e6L) {
      negative = FALSE
      for (start in seq.int(1,length(w),by=1e6L)) {
        z = any(w[seq.int(start,min(length(w),start+1e6L-1))]<0)
        negative = negative || z
        if (isTRUE(negative)) break
      }
    } else negative = any(w<0)
    if (negative) stop('kde2 cannot handle negative weights, as it deals with probability densities')
  }
  if (npoints.all>1) {
    if (is.null(xlim)) xlim=range(x[,1])
    if (is.null(ylim)) ylim=range(x[,2])
  } else {
    if (is.null(xlim)) xlim=range(x[,1])+c(-0.5,0.5)
    if (is.null(ylim)) ylim=range(x[,2])+c(-0.5,0.5)
  }
  if (is.numeric(algorithm)) {
    if (length(algorithm)!=1 || !is.finite(algorithm) || algorithm!=floor(algorithm) || algorithm < 0 || algorithm > 5) stop('Invalid algorithm index.')
    algorithm=c('histogram','gaussian','local','regional','knn','manual')[algorithm+1]
  }

  # make grid spacing and tweak y-range to contain an integer number of pixels
  if (any(!is.finite(c(xlim,ylim))) || diff(xlim)<=0 || diff(ylim)<=0) stop('Grid limits must be finite and increasing.')
  if (is.null(dx)) {
    if (is.null(n)) n = 300
    if (length(n)!=1 || !is.finite(n) || n<1 || n!=floor(n)) stop('n must be a positive integer.')
    nx = n
    dpixel = diff(xlim)/nx
    ny = max(1,round(diff(ylim)/dpixel))
    ylim = ylim+c(-0.5,0.5)*(ny*dpixel-diff(ylim))
  } else {
    if (length(dx)!=1 || !is.finite(dx) || dx<=0) stop('dx must be positive and finite.')
    dpixel = dx
    nx = max(1,ceiling(diff(xlim)/dx-1e-12))
    ny = max(1,ceiling(diff(ylim)/dx-1e-12))
    xlim[2] = xlim[1]+nx*dx
    ylim[2] = ylim[1]+ny*dx
  }

  # Smooth one bandwidth class. Use the same Gaussian support as EBImage's
  # default gblur (three standard deviations on each side).
  # Zero exterior values prevent circular wrap-around at the embedding edges.
  smooth.class = function(map, sigma, kernel=NULL, reference=map) {
    if (sigma<=0) return(map)
    hh = if (is.null(kernel)) ceiling(3*sigma) else (nrow(kernel)-1)/2
    if (hh==0) return(map)
    backend = method
    if (backend=='auto') {
      # Estimate the work without constructing a dense Gaussian kernel first.
      # The coefficient is heuristic and should be calibrated by benchmarking.
      G = as.double(nrow(map)+2*hh)*(ncol(map)+2*hh)
      N = if (transport) sum(reference!=0) else kde2Support(reference)
      backend = if (N*(2*hh+1)^2<8*G*log2(G)) 'direct' else 'fft'
    }
    # For local and regional, consider two one-dimensional passes. Keep explicit
    # FFT and direct methods unchanged, and retain sparse stamping for small classes.
    if (algorithm %in% c('local','regional') && method=='auto') {
      L = 2*hh+1
      G0 = as.double(length(map))
      if (L>=5 && N*L^2>2*(N+G0)*L && (N+G0)*L<8*G*log2(G)) backend = 'separable'
    }
    if (backend=='fft') {
      # gblur constructs and normalises its Gaussian internally.
      # Supplied kernels (e.g. squared kernels for Q) use filter2.
      if (is.null(kernel)) return(EBImage::gblur(map,sigma,radius=2*hh+1,boundary=0))
      return(EBImage::filter2(map,kernel,boundary=0))
    }
    # Construct the same Gaussian as gblur for direct stamping.
    if (is.null(kernel)) {
      kernel = EBImage::makeBrush(2*hh+1,shape='gaussian',sigma=sigma)
      kernel = kernel/sum(kernel)
    }
    if (backend=='separable') {
      kx = kernel[,hh+1]
      ky = kernel[hh+1,]/kernel[hh+1,hh+1]
      # Guard against non-separable support or unexpected kernel definitions.
      if (max(abs(kernel-outer(kx,ky))) <= 1e-14*max(abs(kernel)))
        return(kde2stampSeparable(map,kx,ky,nthreads))
    }
    kde2stampClass(map,kernel,nthreads)
  }

  # determine size of embedding frame
  h = max(1,round(min(c(nx,ny))/10)) # [pixels] thickness of additional margin
  xlim.frame = c(xlim[1]-dpixel*h,xlim[2]+dpixel*h)
  ylim.frame = c(ylim[1]-dpixel*h,ylim[2]+dpixel*h)

  # Fuse selection and indexing for ordinary double matrices; retain generic R fallback.
  nr = nx+2*h; nc = ny+2*h
  delta = c(diff(xlim.frame)/nr,diff(ylim.frame)/nc)
  area = prod(delta)
  fused = is.matrix(x) && typeof(x)=='double' && !is.object(x) && as.double(nr)*nc < .Machine$integer.max
  # For grid-based transport, read bounded chunks instead of cropping the
  # entire particle sample or allocating a moment matrix and class per particle.
  # Keep the existing density-only and individual-bandwidth paths.
  grid.transport = fused && transport && algorithm %in% c('histogram','gaussian','local','regional')
  if (grid.transport) {
    chunk.size = 1e6L
    starts = if (npoints.all>0) seq.int(1,npoints.all,by=chunk.size) else numeric(0)
    read.chunk = function(start, with.v=FALSE) {
      k = seq.int(start,min(npoints.all,start+chunk.size-1))
      xx = x[k,1:2,drop=FALSE]
      z = kde2SelectCells(xx,xlim.frame[1],xlim.frame[2],ylim.frame[1],ylim.frame[2],delta[1],delta[2],nr,nc)
      k = k[z$s]
      list(x=xx[z$s,,drop=FALSE], cells=z$cells,
           w=if (!is.null(w)) w[k] else NULL,
           v=if (with.v) { if (scalar) v[k] else v[k,,drop=FALSE] } else NULL,
           mask=if (with.v && masked) vmask[k] else NULL)
    }
    # Match the global edge guard and the weight scale of the original path.
    # Even one near-edge row requires the griddata convention for all chunks.
    scan = if (!scalar && (is.null(w) || (is.double(w) && !is.object(w))))
      kde2VectorRange(x,if (is.null(w)) numeric(0) else w,xlim.frame,ylim.frame,nr,nc)
    if (!is.null(scan)) {
      npoints = scan$n
      all.cells = scan$valid
      w.min = scan$low
      w.max = scan$high
    } else {
      npoints = 0
      all.cells = TRUE
      w.min = Inf
      w.max = -Inf
      for (start in starts) {
        ch = read.chunk(start)
        nn = nrow(ch$x)
        npoints = npoints+nn
        all.cells = all.cells && !is.null(ch$cells)
        if (nn>0 && !is.null(w)) {
          w.min = min(w.min,min(ch$w))
          w.max = max(w.max,max(ch$w))
        }
      }
      if (exists('ch',inherits=FALSE)) rm(ch)
    }
    # Retain legacy handling of unusual non-finite weights.
    if (npoints>0 && !is.null(w) && !is.finite(w.max)) grid.transport = FALSE
  }
  if (!grid.transport) {
    # Avoid storing particle indices when the density grid is sufficient.
    # Fall back if cropping would change the weight scale or bandwidth.
    binned = NULL
    if (fused && !transport && algorithm %in% c("histogram","gaussian","local","regional") &&
        (is.null(w) || is.double(w)) && npoints.all >= as.double(nr)*nc) {
      local.grid = algorithm=="local"
      regional.grid = algorithm=="regional"
      scale = if (!is.null(w) && algorithm!="histogram") bounds[2] else 1
      unequal = local.grid && !is.null(w) && bounds[1]!=scale
      effective = unequal || (regional.grid && !is.null(w))
      if (!regional.grid || (all(delta==dpixel) && is.finite(scale))) {
        binned = kde2BinDensity(x,if (is.null(w)) numeric(0) else w,xlim.frame,ylim.frame,
                                nr,nc,algorithm!="histogram" && !is.null(w),local.grid,
                                regional.grid,effective,if (scale==0) 1 else scale,nthreads)
      }
    }
    if (!is.null(binned)) {
      npoints = binned$n
    } else {
      if (fused) {
        selected = kde2SelectCells(x,xlim.frame[1],xlim.frame[2],ylim.frame[1],ylim.frame[2],delta[1],delta[2],nr,nc)
        s = selected$s
        cells = selected$cells
        rm(selected)
      } else {
        s = which(x[,1]>=xlim.frame[1] & x[,1]<=xlim.frame[2] & x[,2]>=ylim.frame[1] & x[,2]<=ylim.frame[2])
      }
      npoints = length(s)
    }
  }
  if (algorithm %in% c('gaussian','local','regional','knn')) {
    if (is.null(neff)) neff = 1+min(max(0,npoints-1),max(2,round(log10(npoints+1))))
    if (length(neff)!=1 || !is.numeric(neff) || !is.finite(neff) || neff<1) stop('neff must be finite and at least one')
  }

  # Transport-only helpers. Keep the tested density path intact when v is NULL.
  if (transport) {
    moment.names = if (scalar) c('rho','J','E','B','Q') else c('rho','Jx','Jy','Jgross','Dx','Dy','E','B','Q')
    nm = length(moment.names)
    ib = nm-1L
    iq = nm
    moments = setNames(lapply(moment.names,function(z) matrix(0,nx+2*h,ny+2*h)),moment.names)
    if (masked) moments.masked = moments
  }

  if (npoints>=1) {

    # determine allowed smoothing range in pixel
    sd.min = max(0,sigma.min/dpixel) # [pixel]
    sd.max = min(min(nx,ny)/10,sigma.max/dpixel) # [pixel]

    # Shared logarithmic bandwidth classes for all adaptive/custom algorithms.
    # Class indices refer to bandwidths before multiplication by smoothing.
    if (algorithm %in% c('local','regional','knn','manual')) {
      if (length(sub)!=1 || !is.numeric(sub) || !is.finite(sub) || sub<1 || sub!=floor(sub)) stop('sub must be a positive integer.')
      if (length(smoothing)!=1 || !is.finite(smoothing) || smoothing<=0) stop('smoothing must be positive and finite.')
      if (!is.finite(sd.min) || !is.finite(sd.max) || sd.max<sd.min) stop('Invalid bandwidth limits.')
      idist.max = round(sub*log2(max(sd.max, .Machine$double.xmin)/smoothing))
      idist.min = min(idist.max,round(sub*log2(max(0.1,sd.min/smoothing))))
      zero.class = idist.min-1
      bandwidth.class = function(bw) {
        if (!transport && is.double(bw) && is.finite(idist.max) && is.finite(idist.min))
          return(kde2BandwidthClasses(bw,sub,idist.min,idist.max,sd.min==0,sd.max==0))
        i = pmax(pmin(round(sub*log2(pmax(0.1,bw))),idist.max),idist.min)
        i[which((bw==0 & sd.min==0) | sd.max==0)] = zero.class
        i
      }
      class.bandwidth = function(i) {
        if (i==zero.class) return(0)
        max(sd.min,min(sd.max,2^(i/sub)*smoothing))
      }
    }

    if (transport) {
      # Use the density map for backend selection, not the signed moment maps.
      # Q uses squared kernel coefficients, without renormalizing them.
      # B uses the actual quantized bandwidth, in coordinate units.
      smooth.moments = function(g, bandwidth, reference, density=NULL) {
        z = lapply(seq_len(nm-2L),function(j) {
          a = g[,,j]
          if (j==1 && !is.null(density) && identical(a,reference)) return(density)
          if (all(a==0)) return(a)
          smooth.class(a,bandwidth,reference=reference)
        })
        z[[ib]] = z[[1]]*(bandwidth*dpixel)^2
        if (bandwidth>0) {
          k = EBImage::makeBrush(2*ceiling(3*bandwidth)+1,shape='gaussian',sigma=bandwidth)
          k = k/sum(k)
          z[[iq]] = smooth.class(g[,,iq],bandwidth,k^2,reference=reference)
        } else z[[iq]] = g[,,iq]
        z
      }
      add.gridded.moments = function(g, gm, bandwidth, reference, density=NULL) {
        z = smooth.moments(g,bandwidth,reference,density)
        for (j in seq_len(nm)) moments[[j]] <<- moments[[j]]+z[[j]]
        if (masked) {
          z = smooth.moments(gm,bandwidth,reference)
          for (j in seq_len(nm)) moments.masked[[j]] <<- moments.masked[[j]]+z[[j]]
        }
      }
      select.moments = function(g, sel) {
        a = array(0,dim(g))
        for (j in seq_len(nm)) a[,,j][sel] = g[,,j][sel]
        a
      }
    }

    if (grid.transport) {

      # Aggregate original (unmasked) mass and effective-count grids, and
      # full/masked transport moments. All work arrays are grid- or chunk-sized.
      count = mass.grid = m = q = matrix(0,nr,nc)
      g = array(0,c(nr,nc,nm))
      gm = if (masked) array(0,c(nr,nc,nm)) else NULL
      unequal = !is.null(w) && w.min!=w.max
      effective = !is.null(w) && (algorithm=='regional' || (algorithm=='local' && unequal))
      w.scale = if (is.null(w) || w.max==0) 1 else w.max
      sw = sw2 = 0
      first.cells = integer(0)
      seen = logical(nr*nc)
      same.cells = all.cells
      density.grid = function(xx, ww=NULL, type='density') {
        # For ordinary double weights, accumulate in input order without
        # sorting. Retain griddata for counts and other weight types.
        if (is.double(ww) && !is.object(ww) && type=="density" &&
            is.finite(area) && area>0 && getOption("datatable.optimize",Inf)>=2) {
          return(kde2EdgeMass(xx,ww,xlim.frame[1],ylim.frame[1],
                              diff(xlim.frame),diff(ylim.frame),nr,nc)/area)
        }
        griddata(xx,w=ww,n=c(nr,nc),min=c(xlim.frame[1],ylim.frame[1]),max=c(xlim.frame[2],ylim.frame[2]),type=type)$field
      }

      # Read original columns directly when the two grid conventions
      # agree. Keep chunk boundaries and the original reduction order.
      direct.vector = !is.null(scan) && all.cells && npoints==npoints.all &&
        all(delta==dpixel) && is.double(v) && !is.object(v)
      for (start in starts) {
        if (direct.vector) {
          last = min(npoints.all,start+chunk.size-1)
          z = kde2MomentGridRaw(x,if (is.null(w)) numeric(0) else w,v,FALSE,NULL,vmask,
                                xlim.frame[1],ylim.frame[1],dpixel,nr,nc,start-1,last-start+1)
          ch = list(cells=z$cells)
          wc = if (is.null(w)) numeric(0) else w[start:last]
        } else {
          ch = read.chunk(start,TRUE)
          if (!nrow(ch$x)) next
          wc = if (is.null(ch$w)) numeric(0) else as.numeric(ch$w)
          z = kde2MomentGridRaw(ch$x,wc,ch$v,scalar,NULL,ch$mask,xlim.frame[1],ylim.frame[1],dpixel,nr,nc)
        }
        if (all.cells) {
          base = kde2BaseGrid(ch$cells,wc,nr,nc,effective,w.scale)
          mass.grid = mass.grid+base$mass
          count = count+base$count
          if (effective) { m = m+base$m; q = q+base$q }
        } else {
          # Preserve the original griddata edge convention; fixed-grid
          # unsmoothed counts and density are additive across chunks.
          mass.grid = mass.grid+density.grid(ch$x,ch$w)
          if (algorithm %in% c('local','regional'))
            count = count+density.grid(ch$x,type='counts')
          if (effective) {
            ws = wc/w.scale
            m = m+density.grid(ch$x,ws)
            q = q+density.grid(ch$x,ws^2)
          }
        }
        if (algorithm=='gaussian' && !is.null(w) && w.max>0) {
          ws = wc/w.scale
          sw = sw+sum(ws)
          sw2 = sw2+sum(ws^2)
        }
        g = g+z$full
        if (masked) gm = gm+z$selected
        if (algorithm=='regional') {
          # Class order in the original implementation is the first
          # occurrence in particle order, including zero-weight particles.
          if (direct.vector) {
            if (length(first.cells)==length(seen)) next
            u = if (length(seen)<=length(ch$cells)) kde2FirstVisits(ch$cells,length(seen)) else unique(ch$cells)+1L
          } else {
            mc = kde2MomentCells(ch$x,xlim.frame[1],ylim.frame[1],dpixel,nr,nc)
            if (same.cells && any(mc!=ch$cells+1L)) same.cells = FALSE
            u = unique(mc)
          }
          u = u[!seen[u]]
          first.cells = c(first.cells,u)
          seen[u] = TRUE
        }
      }
      rm(ch,z)
      map = if (all.cells) mass.grid/area else mass.grid

      if (algorithm %in% c('histogram','gaussian')) {

        bandwidth = 0
        if (algorithm=='gaussian' && smoothing>0) {
          N.eff = if (is.null(w)) npoints else if (sw2>0) sw^2/sw2 else 0
          if (N.eff>0) bandwidth = lim(3.5*smoothing*sqrt(nr*as.double(nc)*area*neff/(pi*N.eff))/dpixel,sd.min,sd.max)
        }
        field = smooth.class(map,bandwidth)
        add.gridded.moments(g,gm,bandwidth,map,field)

      } else if (algorithm=='local') {

        if (unequal) {
          if (all.cells) { m = m/area; q = q/area }
          occupied = q>0
          count[occupied] = pmax(1,(m[occupied]/sqrt(q[occupied]))^2*dpixel^2)
        }
        occupied = which(map>0)
        bins = bandwidth.class(3.5*sqrt(neff/pi)/sqrt(count[occupied]))
        field = matrix(0,nr,nc)
        for (i in unique(bins)) {
          sel = occupied[bins==i]
          bandwidth = class.bandwidth(i)
          reference = matrix(0,nr,nc)
          reference[sel] = map[sel]
          density = smooth.class(reference,bandwidth)
          field = field+density
          add.gridded.moments(select.moments(g,sel),if (masked) select.moments(gm,sel) else NULL,bandwidth,reference,density)
        }

      } else {

        # Regional bandwidths depend only on source-pixel mass and squared
        # mass, so the same bandwidth class applies to every particle in a cell.
        if (is.null(w)) {
          m = q = count
        } else if (all.cells) {
          m = m/area*dpixel^2
          q = q/area*dpixel^2
        } else {
          m = m*dpixel^2
          q = q*dpixel^2
        }
        bw = if (sd.max==0) matrix(0,nr,nc) else 7*kde2adaptiveBandwidth(m,q,neff,sd.max/(7*smoothing),nthreads)
        cell.class = bandwidth.class(bw)
        classes = unique(cell.class[first.cells])
        field = matrix(0,nr,nc)

        # Ordinarily, density and moment cell indices agree, so every class
        # is just a subset of the already-binned grids. If the legacy edge
        # guard was triggered or the two cell conventions disagree, re-bin
        # density by class in bounded chunks, preserving the legacy geometry.
        # Cap the extra class grids at 128 MiB (at least one class per batch).
        batch.size = if (same.cells) length(classes) else max(1,min(length(classes),floor(128*1024^2/(8*as.double(nr)*nc))))
        for (first in seq.int(1,length(classes),by=batch.size)) {
          batch = classes[seq.int(first,min(length(classes),first+batch.size-1))]
          if (!same.cells) {
            class.fields = lapply(batch,function(i) matrix(0,nr,nc))
            for (start in starts) {
              ch = read.chunk(start)
              if (!nrow(ch$x)) next
              mc = kde2MomentCells(ch$x,xlim.frame[1],ylim.frame[1],dpixel,nr,nc)
              cl = cell.class[mc]
              for (j in which(batch %in% unique(cl))) {
                sel = which(cl==batch[j])
                wc = if (is.null(ch$w)) NULL else ch$w[sel]
                a = if (all.cells) {
                  kde2BaseGrid(ch$cells[sel],if (is.null(wc)) numeric(0) else as.numeric(wc),nr,nc,FALSE,1)$mass/area
                } else density.grid(ch$x[sel,,drop=FALSE],wc)
                class.fields[[j]] = class.fields[[j]]+a
              }
            }
          }
          for (j in seq_along(batch)) {
            i = batch[j]
            sel = which(cell.class==i)
            if (same.cells) {
              reference = matrix(0,nr,nc)
              reference[sel] = map[sel]
            } else reference = class.fields[[j]]
            bandwidth = class.bandwidth(i)
            density = smooth.class(reference,bandwidth)
            field = field+density
            add.gridded.moments(select.moments(g,sel),if (masked) select.moments(gm,sel) else NULL,bandwidth,reference,density)
          }
        }
      }

    } else {


      if (is.null(binned)) {
        # Fused selection preserves row order. Avoid full-length copies on
        # density grids when all rows survive, including regional smoothing.
        intact = fused && !transport && npoints==npoints.all
        if (!intact && !(fused && !is.null(cells) && !transport && algorithm %in% c("histogram","gaussian","local"))) x = x[s,,drop=FALSE]
        if (!is.null(w) && !intact) w = w[s]
        if (!is.null(sigma) && !fixed.manual && !intact) sigma = sigma[s]

        # Shared source indices for density gridding. Preserve the original
        # griddata path for edge cases and unusually large grids.
        nr = nx+2*h; nc = ny+2*h
        delta = c(diff(xlim.frame)/nr,diff(ylim.frame)/nc)
        area = prod(delta)
        if (!fused) cells = if (as.double(nr)*nc < .Machine$integer.max) kde2Cells(x,xlim.frame[1],ylim.frame[1],delta[1],delta[2],nr,nc) else NULL
        ww = if (is.null(w)) numeric(0) else as.numeric(w)
        edge.cells = fused && !transport && is.null(cells) && algorithm %in% c("local","regional","knn","manual") &&
                     is.finite(area) && area>0 &&
                     (is.null(w) || (is.double(w) && getOption("datatable.optimize",Inf)>=2))
        if (edge.cells)
          cells = kde2EdgeCells(x,xlim.frame[1],ylim.frame[1],diff(xlim.frame),diff(ylim.frame),nr,nc)
      }
      if (transport) {
        # Crop aligned inputs for individual-bandwidth algorithms or the
        # generic fallback. Moments themselves are accumulated in C++.
        v = if (scalar) v[s] else v[s,,drop=FALSE]
        if (masked) vmask = vmask[s]
        moment.grid = function(sel) {
          kde2MomentGridRaw(x,ww,v,scalar,sel,NULL,xlim.frame[1],ylim.frame[1],dpixel,nr,nc)$full
        }
        moment.grid.masked = function(sel) {
          kde2MomentGridRaw(x,ww,v,scalar,sel,vmask,xlim.frame[1],ylim.frame[1],dpixel,nr,nc)
        }
        add.moments = function(sel, bandwidth, reference, density=NULL) {
          if (masked) grids = moment.grid.masked(sel)
          z = smooth.moments(if (masked) grids$full else moment.grid(sel),bandwidth,reference,density)
          for (j in seq_along(moment.names)) moments[[j]] <<- moments[[j]]+z[[j]]
          if (masked && grids$any) {
            z = smooth.moments(grids$selected,bandwidth,reference)
            for (j in seq_along(moment.names)) moments.masked[[j]] <<- moments.masked[[j]]+z[[j]]
          }
        }
      }

      if (algorithm%in%c('histogram','gaussian')) {

        field = if (!is.null(binned)) {
          binned$mass/area
        } else if (is.null(cells) && fused && !transport && is.finite(area) && area>0 &&
                   (is.null(w) || (is.double(w) && getOption("datatable.optimize",Inf)>=2))) {
          # Already cropped. Match griddata's right-closed bins on both axes.
          kde2EdgeMass(x,ww,xlim.frame[1],ylim.frame[1],diff(xlim.frame),diff(ylim.frame),nr,nc)/area
        } else if (is.null(cells)) {
          griddata(rbind(x[,1:2]),w=w,n=c(nx,ny)+2*h,min=c(xlim.frame[1],ylim.frame[1]),max=c(xlim.frame[2],ylim.frame[2]),type='density')$field
        } else kde2MassGrid(cells,ww,nr,nc)/area
        # Global effective surface density, measured over the same window as the cropped sample.
        bandwidth = 0
        if (algorithm=='gaussian' && smoothing>0) {
          N.eff = npoints
          if (!is.null(w)) {
            scale = if ((!is.null(binned) || intact) && is.double(w)) bounds[2] else max(w)
            if (!transport && is.double(w) && is.finite(scale) && scale>0) {
              sums = if (is.null(binned)) kde2WeightSums(w,scale) else binned$sums
              N.eff = sums[1]^2/sums[2]
            } else if (scale>0) {
              ws = w/scale
              N.eff = sum(ws)^2/sum(ws^2)
            } else N.eff = 0
          }
          if (N.eff>0) bandwidth = lim(3.5*smoothing*sqrt(nr*as.double(nc)*area*neff/(pi*N.eff))/dpixel,sd.min,sd.max)
        }
        if (transport) {
          reference = field
          density = smooth.class(field,bandwidth)
          add.moments(seq_len(npoints),bandwidth,reference,density)
          field = density
        }
        if (!transport && algorithm=='gaussian' & smoothing>0) {
          field = smooth.class(field,bandwidth)
        }

      } else if (algorithm=='local') {

        if (!is.null(binned) || !is.null(cells)) {
          if (!is.null(binned)) {
            grids.base = binned
          } else {
            unequal = !is.null(w) && any(w!=w[1])
            grids.base = kde2BaseGrid(cells,ww,nr,nc,unequal,if (unequal) max(w) else 1,edge.cells)
          }
          count = grids.base$count
          map = grids.base$mass/area
          if (unequal && !transport && is.finite(area) && area>0 &&
              is.finite(if (!is.null(binned)) scale else max(w))) {
            count = kde2EffectiveCount(count,grids.base$m,grids.base$q,area,dpixel^2)
          } else if (unequal) {
            m = grids.base$m/area; q = grids.base$q/area
            occupied = q>0
            count[occupied] = pmax(1,(m[occupied]/sqrt(q[occupied]))^2*dpixel^2)
          }
        } else {
          # grid data onto embedding frame
          count = griddata(rbind(x[,1:2]),n=c(nx,ny)+2*h,min=c(xlim.frame[1],ylim.frame[1]),max=c(xlim.frame[2],ylim.frame[2]),type='counts')$field
          map = griddata(rbind(x[,1:2]),w=w,n=c(nx,ny)+2*h,min=c(xlim.frame[1],ylim.frame[1]),max=c(xlim.frame[2],ylim.frame[2]),type='density')$field

          # For unequal weights, replace the ordinary particle count with the effective count.
          # map is a density, so both weighted grids have the same pixel-area conversion.
          # N_eff = (sum(w))^2 / sum(w^2). Rescale weights first to avoid squaring large values.
          # Keep the original unweighted path exactly as it was, including its runtime.
          if (!is.null(w) && any(w != w[1])) {
            w.scale = max(w)
            if (w.scale > 0) {
              ws = w/w.scale
              m = griddata(rbind(x[,1:2]),w=ws,n=c(nx,ny)+2*h,min=c(xlim.frame[1],ylim.frame[1]),max=c(xlim.frame[2],ylim.frame[2]),type='density')$field
              q = griddata(rbind(x[,1:2]),w=ws^2,n=c(nx,ny)+2*h,min=c(xlim.frame[1],ylim.frame[1]),max=c(xlim.frame[2],ylim.frame[2]),type='density')$field
              occupied = q > 0
              count[occupied] = pmax(1,(m[occupied]/sqrt(q[occupied]))^2*dpixel^2)
            }
          }
        }

        # Quantize the source-pixel bandwidths on the shared logarithmic grid.
        occupied = which(map>0)
        bins = bandwidth.class(3.5*sqrt(neff/pi)/sqrt(count[occupied]))
        field = matrix(0,nrow(map),ncol(map))
        if (transport) {
          if (masked) {
            grids = moment.grid.masked(seq_len(npoints))
            g = grids$full
            gm = grids$selected
            rm(grids)
          } else g = moment.grid(seq_len(npoints))
        }
        # Reuse the existing compiled class convolution backend. No changes to
        # the legacy C++ stamping interface are required.
        for (i in unique(bins)) {
          sel = occupied[bins==i]
          bandwidth = class.bandwidth(i)
          reference = matrix(0,nrow(map),ncol(map))
          reference[sel] = map[sel]
          density = smooth.class(reference,bandwidth)
          field = field+density
          if (transport) {
            class.moments = function(g) {
              a = array(0,dim(g))
              for (j in seq_len(nm)) a[,,j][sel] = g[,,j][sel]
              smooth.moments(a,bandwidth,reference,density)
            }
            z = class.moments(g)
            for (j in seq_len(nm)) moments[[j]] = moments[[j]]+z[[j]]
            if (masked) {
              z = class.moments(gm)
              for (j in seq_len(nm)) moments.masked[[j]] = moments.masked[[j]]+z[[j]]
            }
          }
        }

      } else if (fixed.manual && !is.null(cells)) {
        if (!is.finite(sigma) || sigma<0) stop('sigma must be finite and non-negative.')
        bandwidth = class.bandwidth(bandwidth.class(sigma/dpixel))
        field = smooth.class(kde2MassGrid(cells,ww,nr,nc)/area,bandwidth)

      } else if (algorithm%in%c('knn','manual','regional')) {

        direct.classes = FALSE

        if (algorithm=='knn') {

          # parameters fixed by developer
          smoothing.scaling = ifelse(dim(x)[2]==2,3.5,1.6) # overall linear smoothing factor
          k = min(npoints-1,max(0,round(neff)-1)) # exclude the query particle

          # determine smoothing kernel size for each particle (in bins)
          if (k<1) {
            nn = if (npoints==1) dpixel else 0
          } else {
            nn = naboParallel(x,k,nthreads)$distance
          }
          if (scalar && length(nn)==1L && npoints>1L) nn = rep(nn,npoints)
          nn = nn/dpixel # distance to the kth other particle, in pixels
          idist = bandwidth.class(nn*smoothing.scaling)

        } else if (algorithm=='regional') {

          # Build mass and squared-weight grids in the existing embedding frame.
          # Convert density to mass per pixel; rescale weights to avoid overflow.
          # The kth other particle excludes the query particle, whereas the centred square includes it.
          # Use the same small neighbour count as knn, plus the source particle.
          if (!is.finite(smoothing) || smoothing<=0) stop('regional requires positive finite smoothing')
          # Weights are non-negative, so a finite maximum also establishes
          # finiteness without a particle-sized logical temporary.
          max.weight = if (!is.null(binned)) scale else if (is.null(w)) 1 else max(w)
          if (!is.null(binned) || !is.null(cells)) {
            grids.base = if (!is.null(binned)) binned else kde2BaseGrid(cells,ww,nr,nc,!is.null(w),if (max.weight==0) 1 else max.weight,edge.cells)
            if (is.null(w)) { m = grids.base$count; q = m } else {
              m = grids.base$m/area*dpixel^2; q = grids.base$q/area*dpixel^2
            }
          } else if (is.null(w)) {
            m = griddata(x[,1:2,drop=FALSE],n=c(nx,ny)+2*h,min=c(xlim.frame[1],ylim.frame[1]),max=c(xlim.frame[2],ylim.frame[2]),type='counts')$field
            q = m
          } else {
            ws = if (max.weight>0) w/max.weight else w
            m = griddata(x[,1:2,drop=FALSE],w=ws,n=c(nx,ny)+2*h,min=c(xlim.frame[1],ylim.frame[1]),max=c(xlim.frame[2],ylim.frame[2]),type='density')$field*dpixel^2
            q = griddata(x[,1:2,drop=FALSE],w=ws^2,n=c(nx,ny)+2*h,min=c(xlim.frame[1],ylim.frame[1]),max=c(xlim.frame[2],ylim.frame[2]),type='density')$field*dpixel^2
          }

          # Find the first centred neighbourhood reaching the target effective count.
          # Bandwidths returned by C++ are in pixels, before the smoothing multiplier.
          # The C++ estimator returns r/sqrt(pi); multiply by 2 to obtain the
          # equal-area circular radius and by 3.5 to match 2D knn. Limit the
          # search radius accordingly, rather than searching to the final kernel width.
          bw = if (sd.max==0) matrix(0,nrow(m),ncol(m)) else 7*kde2adaptiveBandwidth(m,q,neff,sd.max/(7*smoothing),nthreads)
          # Assign each particle the bandwidth of its source pixel. Match the regular
          # embedding grid, including points exactly on the upper boundary.
          if (!is.null(binned) || (!is.null(cells) && !edge.cells && all(delta==dpixel))) {
            cell.class = bandwidth.class(bw)
            direct.classes = !transport && all(is.finite(cell.class)) && is.finite(max.weight)
            if (!direct.classes) {
              if (!is.null(binned)) {
                # Exceptional non-finite classes require individual indices.
                cells = kde2SelectCells(x,xlim.frame[1],xlim.frame[2],ylim.frame[1],ylim.frame[2],delta[1],delta[2],nr,nc)$cells
                ww = if (is.null(w)) numeric(0) else as.numeric(w)
              }
              idist = cell.class[cells+1L]
            }
          } else {
            ix = pmax(1,pmin(nrow(m),floor((x[,1]-xlim.frame[1])/dpixel)+1))
            iy = pmax(1,pmin(ncol(m),floor((x[,2]-ylim.frame[1])/dpixel)+1))
            idist = bandwidth.class(bw[cbind(ix,iy)])
          }

        } else {

          if (is.null(sigma)) stop('sigma N-vector must be provided for manual algorithm')
          if (any(!is.finite(sigma) | sigma<0)) stop('sigma must be finite and non-negative.')
          if (fixed.manual) sigma = rep(sigma,npoints)
          idist = bandwidth.class(sigma/dpixel)

        }

        # smooth particles from smallest to largest kernel
        field = array(0,c(nx,ny)+2*h)
        if (direct.classes) {
          # Preserve first-particle class order, including zero-weight particles.
          classes = kde2AdaptiveClassOrder(if (is.null(binned)) cells else binned$first,cell.class)
          class.grids = selections = NULL
        } else {
          # Density needs class labels in first-observation order. Avoid
          # hashing every particle when quantised levels span a small range.
          groups = if (!transport && is.double(idist)) kde2ClassGroups(idist,zero.class,idist.max)
          if (is.null(groups)) {
            classes = unique(idist)
            group = match(idist,classes)
          } else {
            classes = groups$classes
            group = groups$group
          }
          # Cap temporary dense class grids at 128 MiB.
          class.grids = if (!is.null(cells) && !anyNA(group) && as.double(nr)*nc*length(classes)*8 <= 128*1024^2) kde2ClassGrids(cells,group,ww,nr,nc,length(classes)) else NULL
          selections = if (transport || is.null(class.grids)) split(seq_len(npoints),factor(group,levels=seq_along(classes))) else NULL
        }
        for (j in seq_along(classes)) {
          i = classes[j]
          sel = if (!is.null(selections)) selections[[j]] else NULL
          if (direct.classes) {
            g = list(field=kde2AdaptiveClassGrid(grids.base$mass,cell.class,i,area))
          } else {
            g = if (!is.null(class.grids)) {
              list(field=class.grids[[j]]/area)
            } else if (is.null(binned) && edge.cells) {
              # Large class sets exceed the dense grid budget. Deposit one
              # class at a time using the already selected right-closed cells.
              weights = if (is.null(w)) numeric(0) else ww[sel]
              list(field=kde2MassGrid(cells[sel],weights,nr,nc)/area)
            } else {
              griddata(x[sel,1:2,drop=FALSE],w=w[sel],n=c(nx,ny)+2*h,
                       min=c(xlim.frame[1],ylim.frame[1]),max=c(xlim.frame[2],ylim.frame[2]),type='density')
            }
          }
          sigma = class.bandwidth(i)
          density = smooth.class(g$field,sigma)
          if (transport) add.moments(sel,sigma,g$field,density)
          field = field+density
        }

      } else {

        stop('Invalid algorithm.')

      }

    } # end legacy particle-level path

    # remove very small negatives due to floating point inaccuracies
    if (is.null(w) || all(w>=0)) field[field<0] = 0

    # reflect boundaries if desired
    if (any(reflect=='left')) field[(h+1):(2*h),] = field[(h+1):(2*h),]+field[h:1,]
    if (any(reflect=='right')) field[(h+nx):(1+nx),] = field[(h+nx):(1+nx),]+field[(h+nx+1):(2*h+nx),]
    if (any(reflect=='bottom')) field[,(h+1):(2*h)] = field[,(h+1):(2*h)]+field[,h:1]
    if (any(reflect=='top')) field[,(h+ny):(1+ny)] = field[,(h+ny):(1+ny)]+field[,(h+ny+1):(2*h+ny)]

    # cut margin of embedding frame
    field = field[h+(1:nx),h+(1:ny)]

    # Save the full-density normalization before applying it to the density.
    if (transport) transport.scale = if (probability && sum(field)>0) 1/(sum(field)*dpixel^2) else 1

    # normalised field
    if (probability && sum(field)>0) field = field/(sum(field)*dpixel^2)

  } else {

    field = array(0,c(nx,ny))

  }

  # make output data
  out = list(field=field,
             x=midseq(xlim[1],xlim[2],nx),
             y=midseq(ylim[1],ylim[2],ny),
             xbreak=seq(xlim[1],xlim[2],length=nx+1),
             ybreak=seq(ylim[1],ylim[2],length=ny+1),
             dpixel=dpixel,
             algorithm=algorithm)
  if (transport) {
    if (npoints==0) transport.scale = 1
    # Apply identical postprocessing to full and masked moment fields.
    finish.transport = function(moments) {
      # Fold reflected moments with the same geometry as density. Vector
      # components normal to the reflecting edge change sign.
      for (j in seq_along(moments)) {
        z = moments[[j]]
        sx = if (moment.names[j] %in% c('Jx','Dx')) -1 else 1
        sy = if (moment.names[j] %in% c('Jy','Dy')) -1 else 1
        if (any(reflect=='left')) z[(h+1):(2*h),] = z[(h+1):(2*h),]+sx*z[h:1,]
        if (any(reflect=='right')) z[(h+nx):(1+nx),] = z[(h+nx):(1+nx),]+sx*z[(h+nx+1):(2*h+nx),]
        if (any(reflect=='bottom')) z[,(h+1):(2*h)] = z[,(h+1):(2*h)]+sy*z[,h:1]
        if (any(reflect=='top')) z[,(h+ny):(1+ny)] = z[,(h+ny):(1+ny)]+sy*z[,(h+ny+1):(2*h+ny)]
        moments[[j]] = z[h+seq_len(nx),h+seq_len(ny),drop=FALSE]*transport.scale^(if (moment.names[j]=='Q') 2 else 1)
      }
      # Remove negative roundoff only from intrinsically nonnegative moments.
      for (j in intersect(c('rho','Jgross','E','B','Q'),moment.names)) moments[[j]][moments[[j]]<0] = 0
      valid = moments$rho>64*.Machine$double.eps*max(moments$rho)
      ratio = function(a) {
        z = matrix(NA_real_,nx,ny)
        z[valid] = a[valid]/moments$rho[valid]
        z
      }
      # Undefined ratios remain NA; clip only roundoff outside physical bounds.
      bounded = function(a,b,lower=0,upper=1) {
        z = matrix(NA_real_,nx,ny)
        ok = valid & is.finite(b) & b>0
        z[ok] = pmax(lower,pmin(upper,a[ok]/b[ok]))
        z
      }
      if (scalar) {
        u = ratio(moments$J)
        effective = matrix(NA_real_,nx,ny)
        ok = valid & moments$Q>0
        effective[ok] = moments$rho[ok]^2/moments$Q[ok]
        return(list(rho=moments$rho,J=moments$J,u=u,E=moments$E,u.sd=sqrt(pmax(ratio(moments$E)-u^2,0)),sigma.eff=sqrt(ratio(moments$B)),neff=effective))
      }
      Jnorm = sqrt(moments$Jx^2+moments$Jy^2)
      Dnorm = sqrt(moments$Dx^2+moments$Dy^2)
      rms = sqrt(moments$rho*moments$E)
      effective = matrix(NA_real_,nx,ny)
      ok = valid & moments$Q>0
      effective[ok] = moments$rho[ok]^2/moments$Q[ok]
      list(rho=moments$rho,J=array(c(moments$Jx,moments$Jy),c(nx,ny,2)),Jgross=moments$Jgross,D=array(c(moments$Dx,moments$Dy),c(nx,ny,2)),E=moments$E,ux=ratio(moments$Jx),uy=ratio(moments$Jy),ux.dir=ratio(moments$Dx),uy.dir=ratio(moments$Dy),net.flux=sqrt(moments$Jx^2+moments$Jy^2),gross.flux=moments$Jgross,directed.density=Dnorm,Cdir=bounded(Jnorm,moments$Jgross),Cnorm=bounded(moments$Jgross,rms),C=bounded(Jnorm,rms),A=bounded(moments$Jx*moments$Dx+moments$Jy*moments$Dy,Jnorm*Dnorm,-1,1),sigma.eff=sqrt(ratio(moments$B)),neff=effective)
    }
    if (scalar) {
      out$scalar = finish.transport(moments)
      if (masked) out$scalarmasked = finish.transport(moments.masked)
    } else {
      out$transport = finish.transport(moments)
      if (masked) out$transportmasked = finish.transport(moments.masked)
    }
  }
  return(out)

}
