#include <Rcpp.h>
#include <RcppParallel.h>
// [[Rcpp::depends(RcppParallel)]]
#include <algorithm>
#include <cmath>
using namespace Rcpp;

struct AdaptiveSearch : public RcppParallel::Worker {
  const RcppParallel::RMatrix<double> m,q,sm,sq;
  RcppParallel::RMatrix<double> out;
  const int nx,ny,rmax;
  const double rootpi,target,maxsigma;
  AdaptiveSearch(NumericMatrix m_, NumericMatrix q_, NumericMatrix sm_, NumericMatrix sq_, NumericMatrix out_, int rmax_, double rootpi_, double target_, double maxsigma_) : m(m_),q(q_),sm(sm_),sq(sq_),out(out_),nx(m_.nrow()),ny(m_.ncol()),rmax(rmax_),rootpi(rootpi_),target(target_),maxsigma(maxsigma_) {}
  void operator()(std::size_t begin, std::size_t end) {
  for(std::size_t y0=begin;y0<end;++y0) {
    const int y=static_cast<int>(y0);
    for(int x=0;x<nx;++x) {
    if(m(x,y)<=0 || q(x,y)<=0) continue;
    // Start with the source pixel (physical half-width 0.5 pixel).
    double prev=m(x,y)/std::sqrt(q(x,y)); prev*=prev;
    double bw=maxsigma;
    // Estimate a subpixel radius under a locally uniform 2D density assumption.
    // This avoids assigning the same minimum bandwidth to every dense pixel.
    if(prev>=target) bw=0.5/rootpi*std::sqrt(target/prev);
    else for(int r=1;r<=rmax;++r) {
      const int l=std::max(0,x-r), u=std::min(nx,x+r+1);
      const int b=std::max(0,y-r), t=std::min(ny,y+r+1);
      const double mass=sm(u,t)-sm(l,t)-sm(u,b)+sm(l,b);
      const double sqw=sq(u,t)-sq(l,t)-sq(u,b)+sq(l,b);
      const double ratio=sqw>0 ? mass/std::sqrt(sqw) : 0;
      const double eff=ratio*ratio;
      // Scan rather than binary search: weighted effective counts need not be monotonic.
      if(eff>=target) {
        const double f=std::max(0.0,std::min(1.0,(target-prev)/(eff-prev)));
        bw=(r-0.5+f)/rootpi;
        break;
      }
      prev=eff;
    }
    out(x,y)=std::min(maxsigma,bw);
  }
  }
  }
};

// Return bandwidths in pixel units for occupied source cells. The two input
// grids contain sums of weights and sums of individual squared weights.
// [[Rcpp::export]]
NumericMatrix kde2adaptiveBandwidth(NumericMatrix m, NumericMatrix q, double target, double maxsigma, int nthreads=1) {
  const int nx=m.nrow(), ny=m.ncol();
  if(q.nrow()!=nx || q.ncol()!=ny || !std::isfinite(maxsigma) || maxsigma<=0 || !std::isfinite(target) || target<=0) stop("Invalid adaptive bandwidth inputs");
  // Integral images have a zero border so every rectangular sum uses four reads.
  // Column-major traversal keeps the inner loop contiguous in memory.
  NumericMatrix sm(nx+1,ny+1), sq(nx+1,ny+1), out(nx,ny);
  for(int y=0;y<ny;++y) {
    double a=0,b=0;
    for(int x=0;x<nx;++x) {
      a+=m(x,y); b+=q(x,y);
      sm(x+1,y+1)=sm(x+1,y)+a;
      sq(x+1,y+1)=sq(x+1,y)+b;
    }
  }
  const double rootpi=std::sqrt(std::acos(-1.0));
  const int rmax=static_cast<int>(std::min(double(std::max(nx,ny)),std::ceil(rootpi*maxsigma)));
  AdaptiveSearch worker(m,q,sm,sq,out,rmax,rootpi,target,maxsigma);
  if(nthreads==1 || ny<2) worker(0,ny);
  else RcppParallel::parallelFor(0,ny,worker,1,nthreads);
  return out;
}
