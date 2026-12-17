#include <Rinternals.h>
#include <sys/resource.h>

SEXP peak_rss(void) {
    struct rusage usage;
    if (getrusage(RUSAGE_SELF, &usage)) error("getrusage failed");
#ifdef __APPLE__
    return ScalarReal(usage.ru_maxrss / 1048576.0);
#elif defined(__linux__)
    return ScalarReal(usage.ru_maxrss / 1024.0);
#else
    error("Unsupported ru_maxrss units");
#endif
}
