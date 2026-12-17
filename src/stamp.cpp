#include <Rcpp.h>
#include <algorithm>
#include <cmath>
#include <vector>
#include <unordered_set>
#include <RcppParallel.h>
// [[Rcpp::depends(RcppParallel)]]
using namespace Rcpp;

// Each task owns output columns in every channel. Preserve x-major source order.
struct FastStampWorker : public RcppParallel::Worker {
  const double *g,*counts,*kern,*ki,*kl;
  double *out;
  const int nr,nc,pad,nm,nk,H,orow,ocol;
  const double s,sdmin,sdmax,d;
  const bool positive;
  const R_xlen_t G,O;
  FastStampWorker(NumericVector a, NumericMatrix c, NumericVector o, int padding, int channels, double scale, double mn, double mx, double step, int nkernels, NumericVector k, NumericVector index, NumericVector length, int maxh, bool pos):
    g(a.begin()),counts(c.begin()),kern(k.begin()),ki(index.begin()),kl(length.begin()),out(o.begin()),nr(c.nrow()),nc(c.ncol()),pad(padding),nm(channels),nk(nkernels),H(maxh),orow(nr+2*pad),ocol(nc+2*pad),s(scale),sdmin(mn),sdmax(mx),d(step),positive(pos),G(static_cast<R_xlen_t>(nr)*nc),O(static_cast<R_xlen_t>(orow)*ocol) {}
  void operator()(std::size_t begin,std::size_t end) {
    const int lo=static_cast<int>(begin),hi=static_cast<int>(end)-1;
    for(int x=0;x<nr;++x) for(int y=std::max(0,lo-pad-H);y<=std::min(nc-1,hi-pad+H);++y) {
      const R_xlen_t src=x+static_cast<R_xlen_t>(nr)*y;
      double m[9]; bool active=false;
      for(int j=0;j<nm;++j) {m[j]=g[src+G*j]; active=active || (positive ? m[j]>0 : m[j]!=0);}
      if(!active) continue;
      double sd=15*s/std::sqrt(counts[src]);
      if(sd<sdmin) sd=sdmin; if(sd>sdmax) sd=sdmax;
      const int i=std::min(nk-1,static_cast<int>(std::round(sd/d)));
      const int h=(std::sqrt(kl[i])-1)/2,L=2*h+1;
      const double* kp=kern+static_cast<int>(ki[i])-1;
      const int cx=x+pad,cy=y+pad;
      const int x0=std::max(0,cx-h),x1=std::min(orow-1,cx+h);
      const int y0=std::max(lo,cy-h),y1=std::min(hi,cy+h);
      for(int j=0;j<nm;++j) {
        if(m[j]==0) continue;
        double* plane=out+O*j;
        for(int ry=y0;ry<=y1;++ry) {
          double* dst=plane+static_cast<R_xlen_t>(orow)*ry;
          for(int rx=x0;rx<=x1;++rx) {
            // Original scalar kernel layout is x-major; moments use y-major.
            const double a=nm==1 ? kp[(rx-cx+h)*L+ry-cy+h] : kp[(ry-cy+h)*L+rx-cx+h];
            if(j==8) dst[rx]+=m[j]*(a*a); else dst[rx]+=m[j]*a;
          }
        }
      }
    }
  }
};
static void fastStampRun(NumericVector g, NumericMatrix counts, NumericVector out,int pad,int nm,double s,double sdmin,double sdmax,double d,int nkernels,NumericVector kern,NumericVector kernindex,NumericVector kernlength,bool positive,int nthreads) {
  if(nthreads<1) stop("Invalid thread count");
  int H=0; for(int i=0;i<nkernels;++i) H=std::max(H,static_cast<int>((std::sqrt(kernlength[i])-1)/2));
  FastStampWorker worker(g,counts,out,pad,nm,s,sdmin,sdmax,d,nkernels,kern,kernindex,kernlength,H,positive);
  const int nc=counts.ncol()+2*pad;
  if(nthreads==1 || nc<2) worker(0,nc);
  else RcppParallel::parallelFor(0,nc,worker,std::max(1,nc/nthreads),nthreads);
}
// [[Rcpp::export]]
NumericMatrix kde2stampxx(NumericMatrix map, NumericMatrix counts, int hmax, double s, double sdmin, double sdmax, double d, int nkernels, NumericVector kern, NumericVector kernindex, NumericVector kernlength, int nthreads=1) {
  NumericMatrix out(map.nrow()+2*hmax,map.ncol()+2*hmax);
  fastStampRun(map,counts,out,hmax,1,s,sdmin,sdmax,d,nkernels,kern,kernindex,kernlength,true,nthreads);
  return out;
}
// [[Rcpp::export]]
NumericMatrix kde2stampSigned(NumericMatrix map, NumericMatrix counts, int hmax, double s, double sdmin, double sdmax, double d, int nkernels, NumericVector kern, NumericVector kernindex, NumericVector kernlength, int nthreads=1) {
  NumericMatrix out(map.nrow()+2*hmax,map.ncol()+2*hmax);
  fastStampRun(map,counts,out,hmax,1,s,sdmin,sdmax,d,nkernels,kern,kernindex,kernlength,false,nthreads);
  return out;
}
template<int NM>
static NumericVector fastMomentsSerial(NumericVector g, NumericMatrix counts, double s, double sdmin, double sdmax, double d, int nkernels, NumericVector kern, NumericVector kernindex, NumericVector kernlength) {
  IntegerVector dim=g.attr("dim");
  const int nr=dim[0], nc=dim[1], nm=dim[2];
  if(nm!=NM) stop("Unexpected moment channel count");
  const R_xlen_t G=static_cast<R_xlen_t>(nr)*nc;
  NumericVector out(G*nm); out.attr("dim")=dim;
  for(int x=0;x<nr;++x) for(int y=0;y<nc;++y) {
    const R_xlen_t src=x+static_cast<R_xlen_t>(nr)*y;
    double m[NM]; bool active=false;
    for(int j=0;j<NM;++j) { m[j]=g[src+G*j]; active=active || m[j]!=0; }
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
    for(int j=0;j<NM;++j) {
      if(m[j]==0) continue;
      double* plane=op+G*j;
      for(int ry=std::max(0,y-h);ry<=std::min(nc-1,y+h);++ry) {
        double* dst=plane+static_cast<R_xlen_t>(nr)*ry;
        const double* row=kp+(ry-y+h)*L;
        if(j==NM-1) {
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

// Specialised five- or nine-channel worker: contiguous kernel rows and separate Q loop.
template<int NM>
struct FastMomentsWorker : public RcppParallel::Worker {
  const double *g,*counts,*kern,*ki,*kl;
  double *out;
  const int nr,nc,nk,H;
  const double s,sdmin,sdmax,d;
  const R_xlen_t G;
  FastMomentsWorker(NumericVector a, NumericMatrix c, NumericVector o,double scale,double mn,double mx,double step,int nkernels,NumericVector k,NumericVector index,NumericVector length,int maxh):
    g(a.begin()),counts(c.begin()),kern(k.begin()),ki(index.begin()),kl(length.begin()),out(o.begin()),nr(c.nrow()),nc(c.ncol()),nk(nkernels),H(maxh),s(scale),sdmin(mn),sdmax(mx),d(step),G(static_cast<R_xlen_t>(nr)*nc) {}
  void operator()(std::size_t begin,std::size_t end) {
    const int lo=static_cast<int>(begin),hi=static_cast<int>(end)-1;
    for(int x=0;x<nr;++x) for(int y=std::max(0,lo-H);y<=std::min(nc-1,hi+H);++y) {
      const R_xlen_t src=x+static_cast<R_xlen_t>(nr)*y;
      double m[NM]; bool active=false;
      for(int j=0;j<NM;++j) {m[j]=g[src+G*j]; active=active || m[j]!=0;}
      if(!active) continue;
      double sd=15*s/std::sqrt(counts[src]);
      if(sd<sdmin) sd=sdmin; if(sd>sdmax) sd=sdmax;
      const int i=std::min(nk-1,static_cast<int>(std::round(sd/d)));
      const int h=(std::sqrt(kl[i])-1)/2,L=2*h+1;
      const double* kp=kern+static_cast<int>(ki[i])-1;
      const int x0=std::max(0,x-h),x1=std::min(nr-1,x+h);
      const int y0=std::max(lo,y-h),y1=std::min(hi,y+h);
      for(int j=0;j<NM;++j) {
        if(m[j]==0) continue;
        double* plane=out+G*j;
        for(int ry=y0;ry<=y1;++ry) {
          double* dst=plane+static_cast<R_xlen_t>(nr)*ry;
          const double* row=kp+(ry-y+h)*L;
          if(j==NM-1) {
            for(int rx=x0;rx<=x1;++rx) {double a=row[rx-x+h]; dst[rx]+=m[j]*(a*a);}
          } else {
            for(int rx=x0;rx<=x1;++rx) dst[rx]+=m[j]*row[rx-x+h];
          }
        }
      }
    }
  }
};
template<int NM>
static NumericVector fastMomentsDispatch(NumericVector g, NumericMatrix counts, double s, double sdmin, double sdmax, double d, int nkernels, NumericVector kern, NumericVector kernindex, NumericVector kernlength, int nthreads=1) {
  IntegerVector dim=g.attr("dim");
  if(nthreads<1) stop("Invalid thread count");
  if(nthreads==1 || counts.ncol()<2) return fastMomentsSerial<NM>(g,counts,s,sdmin,sdmax,d,nkernels,kern,kernindex,kernlength);
  NumericVector out(g.size()); out.attr("dim")=dim;
  int H=0; for(int i=0;i<nkernels;++i) H=std::max(H,static_cast<int>((std::sqrt(kernlength[i])-1)/2));
  FastMomentsWorker<NM> worker(g,counts,out,s,sdmin,sdmax,d,nkernels,kern,kernindex,kernlength,H);
  const int nc=counts.ncol();
  RcppParallel::parallelFor(0,nc,worker,std::max(1,nc/nthreads),nthreads);
  return out;
}

// [[Rcpp::export]]
NumericVector kde2stampFastMoments(NumericVector g, NumericMatrix counts, double s, double sdmin, double sdmax, double d, int nkernels, NumericVector kern, NumericVector kernindex, NumericVector kernlength, int nthreads=1) {
  IntegerVector dim=g.attr("dim");
  if(dim.size()!=3 || (dim[2]!=5 && dim[2]!=9)) stop("Expected five or nine moment channels");
  if(dim[2]==5) return fastMomentsDispatch<5>(g,counts,s,sdmin,sdmax,d,nkernels,kern,kernindex,kernlength,nthreads);
  return fastMomentsDispatch<9>(g,counts,s,sdmin,sdmax,d,nkernels,kern,kernindex,kernlength,nthreads);
}




// Each task owns disjoint output columns; visit source pixels in original order.
struct ClassStampWorker : public RcppParallel::Worker {
  const RcppParallel::RMatrix<double> map, kernel;
  RcppParallel::RMatrix<double> out;
  const int nr,nc,h;
  ClassStampWorker(NumericMatrix m, NumericMatrix k, NumericMatrix o):
    map(m),kernel(k),out(o),nr(m.nrow()),nc(m.ncol()),h((k.nrow()-1)/2) {}
  void operator()(std::size_t begin, std::size_t end) {
    const int lo=static_cast<int>(begin), hi=static_cast<int>(end)-1;
    for(int y=std::max(0,lo-h);y<=std::min(nc-1,hi+h);++y) {
      const int d0=std::max(-h,lo-y), d1=std::min(h,hi-y);
      for(int x=0;x<nr;++x) {
        const double m=map(x,y); if(m==0) continue;
        const int x0=std::max(-h,-x), x1=std::min(h,nr-1-x);
        for(int dy=d0;dy<=d1;++dy)
          for(int dx=x0;dx<=x1;++dx)
            out(x+dx,y+dy)+=m*kernel(dx+h,dy+h);
      }
    }
  }
};
// [[Rcpp::export]]
NumericMatrix kde2stampClass(NumericMatrix map, NumericMatrix kernel, int nthreads=1) {
  const int nr=map.nrow(), nc=map.ncol();
  if(nthreads<1) stop("Invalid thread count");
  NumericMatrix out(nr,nc);
  ClassStampWorker worker(map,kernel,out);
  if(nthreads==1 || nc<2) worker(0,nc);
  else {
    // Coarse stripes limit redundant source scans at task boundaries.
    const std::size_t grain=std::max(1,nc/nthreads);
    RcppParallel::parallelFor(0,nc,worker,grain,nthreads);
  }
  return out;
}

// Signed variant for transport; original density routine is unchanged.



// Multi-channel version of the original kdefast signed stamp. Crop directly
// to the input grid, retaining the original x-major source traversal.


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
List kde2BaseGrid(IntegerVector cells, NumericVector w, int nr, int nc, bool effective, double scale, bool edge=false) {
  NumericMatrix count(nr,nc), mass(nr,nc), m(nr,nc), q(nr,nc);
  for(R_xlen_t i=0;i<cells.size();++i) {
    int j=cells[i]; double a=w.size()?w[i]:1.;
    count[j]+=1.; mass[j]+=a;
    if(effective) {
      const double z=a/scale;
      m[j]+=z;
      if (edge) {
        // griddata receives a separately rounded squared-weight vector.
        const volatile double square=z*z;
        q[j]+=square;
      } else q[j]+=z*z;
    }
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

// Independent columns in pass one; independent destination columns in pass two.
struct SepWorker : public RcppParallel::Worker {
  const RcppParallel::RMatrix<double> src;
  RcppParallel::RMatrix<double> dst;
  const RcppParallel::RVector<double> k;
  const int nr,nc,h;
  const bool first;
  SepWorker(NumericMatrix a, NumericMatrix b, NumericVector kernel, bool f):
    src(a),dst(b),k(kernel),nr(a.nrow()),nc(a.ncol()),h((kernel.size()-1)/2),first(f) {}
  void operator()(std::size_t begin, std::size_t end) {
    for(std::size_t j=begin;j<end;++j) {
      const int y=static_cast<int>(j);
      if(first) {
        for(int x=0;x<nr;++x) {
          const double m=src(x,y); if(m==0) continue;
          for(int dx=std::max(-h,-x);dx<=std::min(h,nr-1-x);++dx)
            dst(x+dx,y)+=m*k[dx+h];
        }
      } else {
        // Ascending source columns preserve the original addition order.
        for(int sy=std::max(0,y-h);sy<=std::min(nc-1,y+h);++sy) {
          const double a=k[y-sy+h];
          for(int x=0;x<nr;++x) dst(x,y)+=src(x,sy)*a;
        }
      }
    }
  }
};
// [[Rcpp::export]]
NumericMatrix kde2stampSeparable(NumericMatrix map, NumericVector kx, NumericVector ky, int nthreads=1) {
  const int nr=map.nrow(), nc=map.ncol();
  if(kx.size()<1 || kx.size()%2!=1 || ky.size()!=kx.size() || nthreads<1) stop("Invalid separable convolution inputs");
  NumericMatrix tmp(nr,nc), out(nr,nc);
  SepWorker first(map,tmp,kx,true), second(tmp,out,ky,false);
  if(nthreads==1 || nc<2) { first(0,nc); second(0,nc); }
  else { RcppParallel::parallelFor(0,nc,first,1,nthreads); RcppParallel::parallelFor(0,nc,second,1,nthreads); }
  return out;
}

// First occurrence order is required for identical class accumulation.
// [[Rcpp::export]]
NumericVector kde2AdaptiveClassOrder(IntegerVector cells, NumericVector classes) {
  std::unordered_set<double> seen;
  std::vector<double> order;
  for (R_xlen_t i=0; i<cells.size(); ++i) {
    double c=classes[cells[i]];
    if (seen.insert(c).second) order.push_back(c);
  }
  return wrap(order);
}

// Allocate only one class grid at a time, retaining the base mass sums.
// [[Rcpp::export]]
NumericMatrix kde2AdaptiveClassGrid(NumericMatrix mass, NumericVector classes, double c, double area) {
  NumericMatrix out(mass.nrow(),mass.ncol());
  for (R_xlen_t i=0; i<mass.size(); ++i)
    if (classes[i]==c) out[i]=mass[i]/area;
  return out;
}

// Select in original row order, with exactly the same boundary guard as kde2Cells.
// Two scans permit exact-sized allocations without N-sized temporary logical arrays.
// [[Rcpp::export]]
List kde2SelectCells(NumericMatrix x, double xmin, double xmax, double ymin, double ymax, double dx, double dy, int nr, int nc) {
  const int n=x.nrow();
  const double *a=x.begin(), *b=a+n;
  auto inside=[&](int i) { return a[i]>=xmin && a[i]<=xmax && b[i]>=ymin && b[i]<=ymax; };
  int k=0;
  for(int i=0;i<n;++i) if(inside(i)) ++k;
  IntegerVector s(k), cells(k);
  bool valid=true; int j=0;
  for(int i=0;i<n;++i) if(inside(i)) {
    s[j]=i+1;
    if(valid) {
      double u=(a[i]-xmin)/dx, v=(b[i]-ymin)/dy;
      if(!std::isfinite(u)||!std::isfinite(v)||std::abs(u-std::round(u))<1e-10||std::abs(v-std::round(v))<1e-10) valid=false;
      else {
        int ix=std::max(0,std::min(nr-1,static_cast<int>(std::floor(u))));
        int iy=std::max(0,std::min(nc-1,static_cast<int>(std::floor(v))));
        cells[j]=ix+nr*iy;
      }
    }
    ++j;
  }
  return List::create(_["s"]=s,_["cells"]=valid ? static_cast<SEXP>(cells) : R_NilValue);
}

// The moment cell convention deliberately matches momentGridImpl (dx on
// both axes), not the potentially slightly different density-grid spacing.
// [[Rcpp::export]]
IntegerVector kde2MomentCells(NumericMatrix x, double xmin, double ymin,
                              double dx, int nr, int nc) {
  IntegerVector cell(x.nrow());
  for (int i=0;i<x.nrow();++i) {
    const int ix=std::max(0,std::min(nr-1,static_cast<int>(std::floor((x(i,0)-xmin)/dx))));
    const int iy=std::max(0,std::min(nc-1,static_cast<int>(std::floor((x(i,1)-ymin)/dx))));
    cell[i]=ix+nr*iy+1;
  }
  return cell;
}

// Deposit the scalar/vector moments directly, without forming any N-by-nm
// matrix. A null selection means all rows; a null mask means full moments only.
// In the grid-based algorithms this receives bounded chunks of the input.
// [[Rcpp::export]]
List kde2MomentGridRaw(NumericMatrix x, NumericVector w, NumericVector v,
                       bool scalar, Nullable<IntegerVector> sel,
                       Nullable<LogicalVector> mask, double xmin, double ymin,
                       double dx, int nr, int nc, int offset=0, int length=-1) {
  const R_xlen_t N=x.nrow(), G=static_cast<R_xlen_t>(nr)*nc;
  const int nm=scalar ? 5 : 9;
  const bool subset=sel.isNotNull(), masked=mask.isNotNull();
  IntegerVector rows;
  LogicalVector selected;
  if (subset) rows=IntegerVector(sel.get());
  if (masked) selected=LogicalVector(mask.get());
  if (x.ncol()<2 || nr<1 || nc<1 || !std::isfinite(dx) || dx<=0 ||
      (w.size()!=0 && w.size()!=N) || v.size()!=N*(scalar ? 1 : 2) ||
      (masked && selected.size()!=N)) stop("Invalid moment grid inputs");
  NumericVector full(G*nm), partial(masked ? G*nm : 0);
  full.attr("dim")=IntegerVector::create(nr,nc,nm);
  if (masked) partial.attr("dim")=IntegerVector::create(nr,nc,nm);
  const double *a=x.begin(), *b=a+N, *u=v.begin(), *vv=scalar ? nullptr : u+N;
  const double *weight=w.size() ? w.begin() : nullptr;
  const int *r=subset ? rows.begin() : nullptr, *m=masked ? selected.begin() : nullptr;
  double *f=full.begin(), *p=partial.begin();
  const double area=dx*dx, invarea=1/area;
  bool any=false;
  // A contiguous vector chunk shares the density and moment cell grid.
  const bool chunk=length>=0;
  if (chunk && (subset || scalar || offset<0 || offset>N || length>N-offset))
    stop("Invalid vector chunk");
  const R_xlen_t K=chunk ? length : (subset ? rows.size() : N);
  IntegerVector cells(chunk ? K : 0);
  for (R_xlen_t k=0;k<K;++k) {
    if ((k & 1048575)==0) checkUserInterrupt();
    const R_xlen_t i=subset ? static_cast<R_xlen_t>(r[k])-1 : (chunk ? offset+k : k);
    if (i<0 || i>=N) stop("Invalid moment selection");
    const bool keep=masked && m[i]==TRUE;
    any=any || keep;
    const double vx=u[i], vy=scalar ? 0 : vv[i];
    const bool finite=std::isfinite(vx) && std::isfinite(vy);
    if (!chunk && !finite) continue;
    const double mass=weight ? weight[i] : 1.;
    const int ix=std::max(0,std::min(nr-1,static_cast<int>(std::floor((a[i]-xmin)/dx))));
    const int iy=std::max(0,std::min(nc-1,static_cast<int>(std::floor((b[i]-ymin)/dx))));
    const R_xlen_t cell=ix+static_cast<R_xlen_t>(nr)*iy;
    // Invalid velocities still contribute to the density grid.
    if (chunk) cells[k]=cell;
    if (!finite) continue;
    double z[9];
    z[0]=mass;
    z[1]=mass*vx;
    if (scalar) {
      z[2]=mass*(vx*vx);
    } else {
      const double speed=std::sqrt(vx*vx+vy*vy);
      z[2]=mass*vy; z[3]=mass*speed;
      z[4]=mass*(speed>0 ? vx/speed : vx);
      z[5]=mass*(speed>0 ? vy/speed : vy);
      z[6]=mass*(speed*speed);
    }
    z[nm-2]=mass;
    z[nm-1]=mass*mass/area;
    for (int j=0;j<nm;++j) {
      const R_xlen_t index=cell+G*j;
      const double value=z[j]*invarea;
      f[index]+=value;
      if (keep) p[index]+=value;
    }
  }
  if (chunk)
    return List::create(_["full"]=full,_["selected"]=partial,_["cells"]=cells);
  return List::create(_["full"]=full,_["selected"]=partial,_["any"]=any);
}

// Already cropped transport chunks. Match griddata's right-closed cells,
// including its divide-then-multiply rounding at internal boundaries.
// [[Rcpp::export]]
NumericMatrix kde2EdgeMass(NumericMatrix x, NumericVector w, double xmin,
                           double ymin, double width, double height, int nr, int nc) {
  if (x.ncol()<2 || (w.size() && w.size()!=x.nrow()) || nr<1 || nc<1 ||
      !(width>0 && height>0)) stop("Invalid edge grid inputs");
  NumericMatrix mass(nr,nc);
  for (int i=0; i<x.nrow(); ++i) {
    const double u=std::ceil((x(i,0)-xmin)/width*nr);
    const double v=std::ceil((x(i,1)-ymin)/height*nc);
    const int ix=std::max(1.,std::min(double(nr),u))-1;
    const int iy=std::max(1.,std::min(double(nc),v))-1;
    mass(ix,iy)+=w.size() ? w[i] : 1.;
  }
  return mass;
}

// Histogram and fixed Gaussian density need only the mass component of
// kde2BaseGrid. Keep the same accumulation order without auxiliary grids.
// [[Rcpp::export]]
NumericMatrix kde2MassGrid(IntegerVector cells, NumericVector w, int nr, int nc) {
  if (nr<1 || nc<1 || (w.size() && w.size()!=cells.size()))
    stop("Invalid mass grid inputs");
  NumericMatrix mass(nr,nc);
  const double *weight=w.size() ? w.begin() : nullptr;
  for (R_xlen_t i=0; i<cells.size(); ++i) {
    const int j=cells[i];
    if (j<0 || j>=mass.size()) stop("Invalid mass grid cell");
    mass[j]+=weight ? weight[i] : 1.;
  }
  return mass;
}

// Distinguish a cropped row (-1) from an ambiguous edge (-2).
struct DensityFrame {
  const double *a, *b;
  double xmin, xmax, ymin, ymax, dx, dy;
  int nr, nc;

  int cell(int i) const {
    if (!(a[i]>=xmin && a[i]<=xmax && b[i]>=ymin && b[i]<=ymax)) return -1;
    const double u=(a[i]-xmin)/dx, v=(b[i]-ymin)/dy;
    if (!std::isfinite(u) || !std::isfinite(v) ||
        std::abs(u-std::round(u))<1e-10 || std::abs(v-std::round(v))<1e-10)
      return -2;
    const int ix=std::max(0,std::min(nr-1,int(std::floor(u))));
    const int iy=std::max(0,std::min(nc-1,int(std::floor(v))));
    return ix+nr*iy;
  }
};

// First pass for ordinary vector fields. Only selected rows determine
// the scale and a single ambiguous edge changes the entire grid convention.
// [[Rcpp::export]]
SEXP kde2VectorRange(NumericMatrix x, NumericVector w, NumericVector xr,
                     NumericVector yr, int nr, int nc) {
  const int n=x.nrow();
  if (x.ncol()<2 || (w.size() && w.size()!=n) || xr.size()!=2 || yr.size()!=2 ||
      nr<1 || nc<1) stop("Invalid vector grid inputs");
  const DensityFrame frame{x.begin(),x.begin()+n,xr[0],xr[1],yr[0],yr[1],
                           (xr[1]-xr[0])/nr,(yr[1]-yr[0])/nc,nr,nc};
  int kept=0;
  bool valid=true;
  double low=R_PosInf, high=R_NegInf;
  for (int i=0; i<n; ++i) {
    if ((i & 1048575)==0) checkUserInterrupt();
    const int cell=frame.cell(i);
    if (cell==-1) continue;
    ++kept;
    if (cell==-2) valid=false;
    if (w.size()) {
      if (!std::isfinite(w[i])) return R_NilValue;
      low=std::min(low,w[i]);
      high=std::max(high,w[i]);
    }
  }
  return List::create(_["n"]=kept,_["valid"]=valid,_["low"]=low,_["high"]=high);
}

// One private integer grid per partition. Counts fit in int because the
// number of matrix rows does. Weighted sums must retain particle order.
struct DensityCounts : RcppParallel::Worker {
  const DensityFrame frame;
  const size_t partitions, size, rows;
  std::vector<int> counts, kept, order, used;

  DensityCounts(DensityFrame f, int parts, int n, bool regional):
    frame(f), partitions(parts), size(f.nr*f.nc), rows(n),
    counts(size*partitions), kept(parts),
    order(regional ? size*partitions : 0), used(parts) {}

  void operator()(size_t begin, size_t end) {
    for (size_t p=begin; p<end; ++p) {
      int *dest=counts.data()+p*size;
      int n=0;
      for (size_t i=p*rows/partitions; i<(p+1)*rows/partitions; ++i) {
        const int j=frame.cell(i);
        if (j==-2) { n=-1; break; }
        if (j>=0) {
          if (!order.empty() && dest[j]==0) order[p*size+used[p]++]=j;
          ++dest[j];
          ++n;
        }
      }
      kept[p]=n;
    }
  }
};

// Preserve particle order and round each square to double before summing.
struct WeightSums {
  long double total=0, squares=0;
  void add(double z) {
    const volatile double square=z*z;
    total+=z;
    squares+=square;
  }
  NumericVector result() const {
    return NumericVector::create(double(total),double(squares));
  }
};

// Concentrated inputs can leave most depositors idle. Sample the same
// destination bands as the router before allocating its work buffers.
static bool balancedBands(const DensityFrame& frame, int n, int parts) {
  int size[8]={};
  const double factor=double(parts)/(frame.nr*frame.nc);
  for (int i=0; i<1024; ++i) {
    const int cell=frame.cell(i*(n/1024));
    if (cell<0 || ++size[int(cell*factor)]>2048/parts) return false;
  }
  return true;
}

// Stable routing of one block to disjoint contiguous regions of the grid.
// Each producer processes one consecutive subrange of the input. Consumers
// read those subranges in order, so additions never change order in a cell.
struct RoutedMass : RcppParallel::Worker {
  struct Hit { int cell, row; };
  const DensityFrame frame;
  const double *weight;
  double *mass;
  unsigned char *seen=nullptr;
  double *count=nullptr, *m=nullptr, *q=nullptr;
  double scale=1;
  const int parts;
  const double factor;
  int start=0, length=0;
  bool deposit=false;
  std::vector<int> cells, kept, limits;
  std::vector<Hit> hits;
  RoutedMass(DensityFrame f,const double *w,double *dest,int p):
    frame(f),weight(w),mass(dest),parts(p),factor(double(p)/(f.nr*f.nc)),
    cells(524288),kept(p),limits(p*(p+1)),hits(cells.size()) {}
  void route(int p) {
    const int lo=p*length/parts, hi=(p+1)*length/parts;
    int *bound=limits.data()+p*(parts+1);
    int offset[8]={};
    for (int j=lo;j<hi;++j) {
      const int c=frame.cell(start+j);
      if (c==-2) { kept[p]=-1; return; }
      cells[j]=c;
      if (c>=0) ++offset[int(c*factor)];
    }
    bound[0]=lo;
    for (int t=0;t<parts;++t) {
      bound[t+1]=bound[t]+offset[t];
      offset[t]=bound[t];
    }
    kept[p]=bound[parts]-lo;
    for (int j=lo;j<hi;++j) {
      const int c=cells[j];
      if (c>=0) hits[offset[int(c*factor)]++]={c,start+j};
    }
  }
  void operator()(size_t begin,size_t end) {
    for (size_t t=begin;t<end;++t) {
      if (!deposit) { route(t); continue; }
      for (int p=0;p<parts;++p) {
        const int *bound=limits.data()+p*(parts+1);
        if (m) {
          for (int j=bound[t]; j<bound[t+1]; ++j) {
            const int c=hits[j].cell;
            const double value=weight[hits[j].row], z=value/scale;
            mass[c]+=value;
            if (count) count[c]+=1.;
            else if (seen[c]) cells[hits[j].row-start]=-1;
            else seen[c]=1;
            m[c]+=z;
            q[c]+=z*z;
          }
        } else if (count) {
          // Equal local weights still require ordered double additions.
          for (int j=bound[t]; j<bound[t+1]; ++j) {
            const int c=hits[j].cell;
            mass[c]+=weight[hits[j].row];
            count[c]+=1.;
          }
        } else {
          for (int j=bound[t]; j<bound[t+1]; ++j)
            mass[hits[j].cell]+=weight[hits[j].row];
        }
      }
    }
  }
};

// Bin density without storing a row and cell per particle.
// On ambiguous edges defer to the existing griddata convention.
// [[Rcpp::export]]
SEXP kde2BinDensity(NumericMatrix x, NumericVector w, NumericVector xrange,
                   NumericVector yrange, int nr, int nc, bool requireAll,
                   bool local, bool regional, bool effective, double scale, int nthreads) {
  const int n=x.nrow();
  if (x.ncol()<2 || (w.size() && w.size()!=n) || xrange.size()!=2 ||
      yrange.size()!=2 || nr<1 || nc<1) stop("Invalid density grid inputs");
  const double xmin=xrange[0], xmax=xrange[1], ymin=yrange[0], ymax=yrange[1];
  const double dx=(xmax-xmin)/nr, dy=(ymax-ymin)/nc;
  const double *a=x.begin(), *b=a+n, *weight=w.size() ? w.begin() : nullptr;
  NumericMatrix mass(nr,nc);
  NumericMatrix count, m, q;
  if (local && weight) count=NumericMatrix(nr,nc);
  if (effective) { m=NumericMatrix(nr,nc); q=NumericMatrix(nr,nc); }
  // Store first occurrences, including zero-mass cells, in particle order.
  std::vector<unsigned char> seen(regional ? mass.size() : 0);
  std::vector<int> first;
  if (regional) first.reserve(mass.size());
  int kept=0;
  const DensityFrame frame{a,b,xmin,xmax,ymin,ymax,dx,dy,nr,nc};
  const bool routeAdaptive=(effective || local) && n/16>=mass.size() &&
    (!local || nthreads>=6 || n>=16000000);
  const bool routeGaussian=requireAll && !local && !regional && n/16>=mass.size();
  if (weight && (!requireAll || routeAdaptive || routeGaussian) && nthreads>=4 && n>=1000000 &&
      (!routeAdaptive || balancedBands(frame,n,std::min(8,nthreads)))) {
    const int parts=std::min(8,nthreads);
    RoutedMass bins(frame,weight,mass.begin(),parts);
    if (routeAdaptive) {
      if (local) bins.count=count.begin();
      else bins.seen=seen.data();
      if (effective) {
        bins.m=m.begin();
        bins.q=q.begin();
      }
      bins.scale=scale;
    }
    WeightSums sums;
    while (bins.start<n) {
      checkUserInterrupt();
      bins.length=std::min(n-bins.start,int(bins.cells.size()));
      bins.deposit=false;
      RcppParallel::parallelFor(0,parts,bins,1,parts);
      for (int amount : bins.kept) {
        if (amount<0) return R_NilValue;
        kept+=amount;
      }
      if (requireAll && kept!=bins.start+bins.length) return R_NilValue;
      // Keep the Gaussian effective weight sums in strict input order.
      if (routeGaussian)
        for (int i=bins.start; i<bins.start+bins.length; ++i)
          sums.add(weight[i]/scale);
      bins.deposit=true;
      RcppParallel::parallelFor(0,parts,bins,1,parts);
      // The depositors marked repeated cells. Recover first appearances
      // in input order, including cells whose initial weight was zero.
      if (regional && first.size()<size_t(mass.size()))
        for (int j=0; j<bins.length; ++j)
          if (bins.cells[j]>=0) first.push_back(bins.cells[j]);
      bins.start+=bins.length;
    }
    if (routeGaussian)
      return List::create(_["mass"]=mass,_["n"]=n,_["sums"]=sums.result());
    if (routeAdaptive)
      return List::create(_["mass"]=mass,_["n"]=n,_["first"]=first,
                          _["count"]=count,_["m"]=m,_["q"]=q);
    return List::create(_["mass"]=mass,_["n"]=kept);
  }
  if (weight && requireAll && !local && !regional) {
    // Weighted Gaussian density also needs the global effective count.
    WeightSums sums;
    for (int i=0; i<n; ++i) {
      if ((i & 1048575)==0) checkUserInterrupt();
      const int cell=frame.cell(i);
      if (cell<0) return R_NilValue;
      mass[cell]+=weight[i];
      sums.add(weight[i]/scale);
    }
    return List::create(_["mass"]=mass,_["n"]=n,_["sums"]=sums.result());
  }
  // Nearby moment values share a cache line on dense weighted inputs.
  // Bound the temporary storage, and unpack only after deposition.
  if (effective && weight && n/16>=mass.size() && mass.size()<=524288) {
    struct Bin { double mass, count, m, q; };
    std::vector<Bin> bins(mass.size());
    for (int i=0; i<n; ++i) {
      if ((i & 1048575)==0) checkUserInterrupt();
      const int cell=frame.cell(i);
      if (cell<0) return R_NilValue;
      Bin& bin=bins[cell];
      if (regional && bin.count==0) first.push_back(cell);
      const double value=weight[i], z=value/scale;
      bin.mass+=value;
      bin.count+=1.;
      bin.m+=z;
      bin.q+=z*z;
    }
    for (R_xlen_t j=0; j<mass.size(); ++j) {
      const Bin& bin=bins[j];
      mass[j]=bin.mass;
      if (local) count[j]=bin.count;
      m[j]=bin.m;
      q[j]=bin.q;
    }
    return List::create(_["mass"]=mass,_["n"]=n,_["first"]=first,
                        _["count"]=count,_["m"]=m,_["q"]=q);
  }
  // Bound scratch storage to 16 MiB and use only well-populated grids.
  if (!weight && (!regional || n>=4000000) && nthreads>1 && n>=1000000 && n/16>=mass.size()) {
    const size_t bytes=sizeof(int)*(regional ? 2 : 1);
    const int parts=std::min(nthreads,int((16*1024*1024/bytes)/mass.size()));
    if (parts>=2) {
      DensityCounts bins(frame,parts,n,regional);
      RcppParallel::parallelFor(0,parts,bins,1,parts);
      for (int p=0; p<parts; ++p) {
        if (bins.kept[p]<0) return R_NilValue;
        kept+=bins.kept[p];
        // Previous partitions already contributed to mass. A zero there
        // identifies a cell first encountered in this partition.
        for (int k=0; k<bins.used[p]; ++k) {
          const int cell=bins.order[p*bins.size+k];
          if (mass[cell]==0) first.push_back(cell);
        }
        for (size_t j=0; j<bins.size; ++j) mass[j]+=bins.counts[p*bins.size+j];
      }
      if (regional)
        return List::create(_["mass"]=mass,_["n"]=kept,_["count"]=mass,_["first"]=first);
      return List::create(_["mass"]=mass,_["n"]=kept,_["count"]=mass);
    }
  }
  for (int i=0; i<n; ++i) {
    if ((i & 1048575)==0) checkUserInterrupt();
    const int cell=frame.cell(i);
    if (cell<0) {
      if (cell==-2 || requireAll) return R_NilValue;
      continue;
    }
    const double value=weight ? weight[i] : 1.;
    if (regional) {
      if (!seen[cell]) { seen[cell]=1; first.push_back(cell); }
    }
    mass[cell]+=value;
    if (local && weight) count[cell]+=1.;
    if (effective) {
      const double z=value/scale;
      m[cell]+=z; q[cell]+=z*z;
    }
    ++kept;
  }
  return List::create(_["mass"]=mass,_["n"]=kept,_["first"]=first,_["count"]=weight ? count : mass,
                      _["m"]=m,_["q"]=q);
}

// Match R's sum(w/scale) and sum((w/scale)^2) in particle order.
// Round the square to double before accumulation, as in the R vector.
// [[Rcpp::export]]
NumericVector kde2WeightSums(NumericVector w, double scale) {
  WeightSums sums;
  for (R_xlen_t i=0; i<w.size(); ++i) {
    if ((i & 1048575)==0) checkUserInterrupt();
    sums.add(w[i]/scale);
  }
  return sums.result();
}

// The R expression starts with pmax(0.1, bw) and returns a flat vector.
// Retain the same ties-to-even rounding and the separate zero class.
// [[Rcpp::export]]
NumericVector kde2BandwidthClasses(NumericVector bw, double sub, double lower,
                                   double upper, bool allowZero, bool allZero) {
  NumericVector out=no_init(bw.size());
  for (R_xlen_t i=0; i<bw.size(); ++i) {
    const double b=bw[i];
    if (std::isnan(b)) out[i]=b;
    else if (allZero || (allowZero && b==0)) out[i]=lower-1;
    else {
      const double level=std::nearbyint(sub*std::log2(std::max(.1,b)));
      out[i]=std::max(lower,std::min(upper,level));
    }
  }
  return out;
}

// Count support without allocating a logical grid. Preserve sum(x!=0)
// semantics for missing values during automatic backend selection.
// [[Rcpp::export]]
double kde2Support(NumericVector map) {
  R_xlen_t occupied=0;
  for (double z : map) {
    if (std::isnan(z)) return NA_REAL;
    occupied+=z!=0;
  }
  return double(occupied);
}

// Compact integral bandwidths have a small, known range. Assign labels in
// first-particle order without unique() and match() hash tables. Fall back
// for exceptional values and unusually fine bandwidth subdivisions.
// [[Rcpp::export]]
SEXP kde2ClassGroups(NumericVector levels, double lower, double upper) {
  const double span=upper-lower;
  if (!std::isfinite(span) || span<0 || span>4095) return R_NilValue;
  std::vector<int> labels(int(span)+1,0);
  std::vector<double> classes;
  IntegerVector group=no_init(levels.size());
  for (R_xlen_t i=0; i<levels.size(); ++i) {
    const double offset=levels[i]-lower;
    if (!(offset>=0 && offset<=span) || offset!=std::floor(offset)) return R_NilValue;
    int& label=labels[int(offset)];
    if (!label) {
      classes.push_back(levels[i]);
      label=classes.size();
    }
    group[i]=label;
  }
  return List::create(_["classes"]=classes,_["group"]=group);
}

// Already cropped rows, with griddata's right-closed indexing. Reuse the
// indices for counts, mass, and both effective-weight grids.
// [[Rcpp::export]]
IntegerVector kde2EdgeCells(NumericMatrix x, double xmin, double ymin,
                            double width, double height, int nr, int nc) {
  if (x.ncol()<2 || nr<1 || nc<1 || !(width>0 && height>0))
    stop("Invalid edge grid inputs");
  IntegerVector cell=no_init(x.nrow());
  for (int i=0; i<x.nrow(); ++i) {
    const double u=std::ceil((x(i,0)-xmin)/width*nr);
    const double v=std::ceil((x(i,1)-ymin)/height*nc);
    const int ix=std::max(1.,std::min(double(nr),u))-1;
    const int iy=std::max(1.,std::min(double(nc),v))-1;
    cell[i]=ix+nr*iy;
  }
  return cell;
}

// Validate ordinary density weights while finding their common scale.
// Preserve the R checks and their diagnostics for exceptional values.
// [[Rcpp::export]]
SEXP kde2WeightRange(NumericVector w, bool validateOnly=false) {
  if (validateOnly) {
    for (double z : w) if (!(z>=0)) return R_NilValue;
    return LogicalVector::create(true);
  }
  double low=R_PosInf, high=0;
  for (double z : w) {
    if (!(z>=0)) return R_NilValue;
    low=std::min(low,z);
    high=std::max(high,z);
  }
  return NumericVector::create(low,high);
}

// Evaluate the existing density-to-effective-count formula in one pass.
// Keep both area divisions: cancelling them changes rounding at class cuts.
// [[Rcpp::export]]
NumericMatrix kde2EffectiveCount(NumericMatrix count, NumericMatrix m,
                                 NumericMatrix q, double area, double pixelArea) {
  if (m.size()!=count.size() || q.size()!=count.size())
    stop("Inconsistent local grids");
  NumericMatrix out(no_init(count.nrow(),count.ncol()));
  for (R_xlen_t j=0; j<count.size(); ++j) {
    const double sq=q[j]/area;
    if (sq>0) {
      const double ratio=(m[j]/area)/std::sqrt(sq);
      const double value=(ratio*ratio)*pixelArea;
      out[j]=value<1 ? 1 : value;
    } else out[j]=count[j];
  }
  return out;
}

// Regional transport needs the first visit to each cell in input order.
// Merge these chunk lists in R without hashing every particle.
// [[Rcpp::export]]
IntegerVector kde2FirstVisits(IntegerVector cells, int size) {
  if (size<1) stop("Invalid grid size");
  std::vector<unsigned char> seen(size);
  std::vector<int> first;
  first.reserve(std::min(R_xlen_t(size),cells.size()));
  for (int cell : cells) {
    if (cell<0 || cell>=size) stop("Invalid cell");
    if (!seen[cell]) {
      seen[cell]=1;
      first.push_back(cell+1);
      if (first.size()==size_t(size)) break;
    }
  }
  return wrap(first);
}
