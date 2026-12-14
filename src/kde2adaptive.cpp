#include <Rcpp.h>
#include <algorithm>
#include <cmath>
using namespace Rcpp;

// Return bandwidths in pixel units for occupied source cells. The two input
// grids contain sums of weights and sums of individual squared weights.
// [[Rcpp::export]]
NumericMatrix kde2adaptiveBandwidth(NumericMatrix m, NumericMatrix q, double target, double maxsigma) {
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
  for(int y=0;y<ny;++y) for(int x=0;x<nx;++x) {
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
  return out;
}
