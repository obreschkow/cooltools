#include <Rcpp.h>
using namespace Rcpp;

// [[Rcpp::export]]
NumericMatrix kde2stampxx(NumericMatrix map, NumericMatrix counts, int hmax, double s, double sdmin, double sdmax, double d, int nkernels,
                    NumericVector kern, NumericVector kernindex, NumericVector kernlength) {

  int nx = map(_,1).size();
  int ny = map(1,_).size();
  NumericMatrix out(nx+2*hmax,ny+2*hmax);

  for (int ix = 0; ix<nx; ix++) {
    for (int iy = 0; iy<ny; iy++) {
      if (map(ix,iy)>0) {
        double sdpixel = 15*s/sqrt(counts(ix,iy));
        if (sdpixel<sdmin) sdpixel=sdmin;
        if (sdpixel>sdmax) sdpixel=sdmax;
        int i = round(sdpixel/d);
        if (i>=nkernels) i = nkernels-1;
        int h = (sqrt(kernlength[i])-1)/2;
        int k = kernindex[i]-1;
        for (int rx = ix+hmax-h; rx<=ix+hmax+h; rx++) {
          for (int ry = iy+hmax-h; ry<=iy+hmax+h; ry++) {
            out(rx,ry) = out(rx,ry)+map(ix,iy)*kern[k++];
          }
        }
      }
    }
  }

  return out;
}

// Stamp one symmetric discrete kernel onto a grid, clipping at its edges.
// Traverse source columns and contiguous destination rows for cache locality.
// [[Rcpp::export]]
NumericMatrix kde2stampClass(NumericMatrix map, NumericMatrix kernel) {
  const int nr=map.nrow(), nc=map.ncol(), h=(kernel.nrow()-1)/2;
  NumericMatrix out(nr,nc);
  for(int y=0;y<nc;++y) for(int x=0;x<nr;++x) {
    const double m=map(x,y);
    if(m==0) continue;
    for(int dy=std::max(-h,-y);dy<=std::min(h,nc-1-y);++dy)
      for(int dx=std::max(-h,-x);dx<=std::min(h,nr-1-x);++dx)
        out(x+dx,y+dy)+=m*kernel(dx+h,dy+h);
  }
  return out;
}

// Signed variant for transport; original density routine is unchanged.
// [[Rcpp::export]]
NumericMatrix kde2stampSigned(NumericMatrix map, NumericMatrix counts, int hmax, double s, double sdmin, double sdmax, double d, int nkernels,
                    NumericVector kern, NumericVector kernindex, NumericVector kernlength) {

  int nx = map(_,1).size();
  int ny = map(1,_).size();
  NumericMatrix out(nx+2*hmax,ny+2*hmax);

  for (int ix = 0; ix<nx; ix++) {
    for (int iy = 0; iy<ny; iy++) {
      if (map(ix,iy)!=0) {
        double sdpixel = 15*s/sqrt(counts(ix,iy));
        if (sdpixel<sdmin) sdpixel=sdmin;
        if (sdpixel>sdmax) sdpixel=sdmax;
        int i = round(sdpixel/d);
        if (i>=nkernels) i = nkernels-1;
        int h = (sqrt(kernlength[i])-1)/2;
        int k = kernindex[i]-1;
        for (int rx = ix+hmax-h; rx<=ix+hmax+h; rx++) {
          for (int ry = iy+hmax-h; ry<=iy+hmax+h; ry++) {
            out(rx,ry) = out(rx,ry)+map(ix,iy)*kern[k++];
          }
        }
      }
    }
  }

  return out;
}


// Multi-channel version of the original kdefast signed stamp. Crop directly
// to the input grid, retaining the original x-major source traversal.
// [[Rcpp::export]]
NumericVector kde2stampFastMoments(NumericVector g, NumericMatrix counts, double s, double sdmin, double sdmax, double d, int nkernels, NumericVector kern, NumericVector kernindex, NumericVector kernlength) {
  IntegerVector dim=g.attr("dim");
  const int nr=dim[0], nc=dim[1], nm=dim[2];
  if(nm!=9) stop("Expected nine moment channels");
  const R_xlen_t G=static_cast<R_xlen_t>(nr)*nc;
  NumericVector out(G*nm); out.attr("dim")=dim;
  for(int x=0;x<nr;++x) for(int y=0;y<nc;++y) {
    const R_xlen_t src=x+static_cast<R_xlen_t>(nr)*y;
    double m[9]; bool active=false;
    for(int j=0;j<nm;++j) { m[j]=g[src+G*j]; active=active || m[j]!=0; }
    if(!active) continue;
    double sd=15*s/std::sqrt(counts(x,y));
    if(sd<sdmin) sd=sdmin;
    if(sd>sdmax) sd=sdmax;
    int i=std::min(nkernels-1,static_cast<int>(std::round(sd/d)));
    int h=(std::sqrt(kernlength[i])-1)/2, k=kernindex[i]-1;
    // Kernel is symmetric; traverse contiguous destination rows.
    const int L=2*h+1;
    const double* kp=kern.begin()+k;
    double* op=out.begin();
    for(int j=0;j<nm;++j) {
      if(m[j]==0) continue;
      double* plane=op+G*j;
      for(int ry=std::max(0,y-h);ry<=std::min(nc-1,y+h);++ry) {
        double* dst=plane+static_cast<R_xlen_t>(nr)*ry;
        const double* row=kp+(ry-y+h)*L;
        if(j==nm-1) {
          for(int rx=std::max(0,x-h);rx<=std::min(nr-1,x+h);++rx) {
            double a=row[rx-x+h]; dst[rx]+=m[j]*(a*a);
          }
        } else {
          for(int rx=std::max(0,x-h);rx<=std::min(nr-1,x+h);++rx)
            dst[rx]+=m[j]*row[rx-x+h];
        }
      }
    }
  }
  return out;
}

// Shared binning implementation. A null mask avoids allocating selected grids.
static List momentGridImpl(NumericMatrix x, NumericMatrix values, IntegerVector sel, const int* mask, double xmin, double ymin, double dx, int nr, int nc) {
  const R_xlen_t G = static_cast<R_xlen_t>(nr)*nc;
  const int nm = values.ncol(), N = values.nrow();
  NumericVector full(G*nm), selected(mask ? G*nm : 0);
  full.attr("dim") = IntegerVector::create(nr,nc,nm);
  if(mask) selected.attr("dim") = IntegerVector::create(nr,nc,nm);
  double* f = full.begin(); double* m = selected.begin();
  const double* a = values.begin(); const double* xy = x.begin();
  const double invarea = 1/(dx*dx);
  bool any = false;
  for(R_xlen_t k=0;k<sel.size();++k) {
    const int i=sel[k]-1;
    const int ix=std::max(0,std::min(nr-1,static_cast<int>(std::floor((xy[i]-xmin)/dx))));
    const int iy=std::max(0,std::min(nc-1,static_cast<int>(std::floor((xy[i+x.nrow()]-ymin)/dx))));
    const R_xlen_t cell=ix+static_cast<R_xlen_t>(nr)*iy;
    const bool keep=mask && mask[i];
    any = any || keep;
    for(int j=0;j<nm;++j) {
      const R_xlen_t idx=cell+G*j;
      const double value=a[i+static_cast<R_xlen_t>(N)*j];
      f[idx]+=value*invarea;
      if(keep) m[idx]+=value*invarea;
    }
  }
  return List::create(_["full"]=full,_["selected"]=selected,_["any"]=any);
}

// [[Rcpp::export]]
NumericVector kde2MomentGrid(NumericMatrix x, NumericMatrix values, IntegerVector sel, double xmin, double ymin, double dx, int nr, int nc) {
  List out=momentGridImpl(x,values,sel,nullptr,xmin,ymin,dx,nr,nc);
  return as<NumericVector>(out["full"]);
}

// [[Rcpp::export]]
List kde2MomentGridMasked(NumericMatrix x, NumericMatrix values, IntegerVector sel, LogicalVector mask, double xmin, double ymin, double dx, int nr, int nc) {
  return momentGridImpl(x,values,sel,mask.begin(),xmin,ymin,dx,nr,nc);
}

// Compute cell indices once. Return NULL near a grid edge, where the
// installed griddata implementation's floating-point convention is retained.
// [[Rcpp::export]]
SEXP kde2Cells(NumericMatrix x, double xmin, double ymin, double dx, double dy, int nr, int nc) {
  IntegerVector cells(x.nrow());
  for(int i=0;i<x.nrow();++i) {
    double a=(x(i,0)-xmin)/dx, b=(x(i,1)-ymin)/dy;
    if(!std::isfinite(a)||!std::isfinite(b)||std::abs(a-std::round(a))<1e-10||std::abs(b-std::round(b))<1e-10) return R_NilValue;
    int ix=std::max(0,std::min(nr-1,static_cast<int>(std::floor(a))));
    int iy=std::max(0,std::min(nc-1,static_cast<int>(std::floor(b))));
    cells[i]=ix+nr*iy;
  }
  return cells;
}

// Accumulate counts, weights and optionally scaled first/second moments.
// [[Rcpp::export]]
List kde2BaseGrid(IntegerVector cells, NumericVector w, int nr, int nc, bool effective, double scale) {
  NumericMatrix count(nr,nc), mass(nr,nc), m(nr,nc), q(nr,nc);
  for(R_xlen_t i=0;i<cells.size();++i) {
    int j=cells[i]; double a=w.size()?w[i]:1.;
    count[j]+=1.; mass[j]+=a;
    if(effective) { double z=a/scale; m[j]+=z; q[j]+=z*z; }
  }
  return List::create(_["count"]=count,_["mass"]=mass,_["m"]=m,_["q"]=q);
}

// Bin all bandwidth classes in one traversal, preserving input order.
// [[Rcpp::export]]
List kde2ClassGrids(IntegerVector cells, IntegerVector group, NumericVector w, int nr, int nc, int ng) {
  List out(ng); std::vector<double*> ptr(ng);
  for(int j=0;j<ng;++j) { NumericMatrix a(nr,nc); out[j]=a; ptr[j]=a.begin(); }
  for(R_xlen_t i=0;i<cells.size();++i) ptr[group[i]-1][cells[i]]+=w.size()?w[i]:1.;
  return out;
}

// Two clipped one-dimensional stamps, using the exact separable factors.
// [[Rcpp::export]]
NumericMatrix kde2stampSeparable(NumericMatrix map, NumericVector kx, NumericVector ky) {
  const int nr=map.nrow(), nc=map.ncol(), h=(kx.size()-1)/2;
  NumericMatrix tmp(nr,nc), out(nr,nc);
  for(int y=0;y<nc;++y) {
    const double* src=map.begin()+static_cast<R_xlen_t>(nr)*y;
    double* dst=tmp.begin()+static_cast<R_xlen_t>(nr)*y;
    for(int x=0;x<nr;++x) {
      const double m=src[x]; if(m==0) continue;
      for(int dx=std::max(-h,-x);dx<=std::min(h,nr-1-x);++dx)
        dst[x+dx]+=m*kx[dx+h];
    }
  }
  for(int y=0;y<nc;++y) {
    const double* src=tmp.begin()+static_cast<R_xlen_t>(nr)*y;
    for(int dy=std::max(-h,-y);dy<=std::min(h,nc-1-y);++dy) {
      double* dst=out.begin()+static_cast<R_xlen_t>(nr)*(y+dy);
      const double a=ky[dy+h];
      for(int x=0;x<nr;++x) dst[x]+=src[x]*a;
    }
  }
  return out;
}
