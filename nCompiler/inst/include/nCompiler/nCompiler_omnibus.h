// This file will manage includes that need to happen first,
// based on flags that have been set.
//
// Such use of flags may seem to risk complication, but in this
// case it simplifies what needs to be generated on the fly,
// and we hope the flags are readable.
//
// Both Rcpp and cereal have needs for the order of inclusion
// so that all template overloads are forward-declared before use.
// Rcpp manages this by saying to include RcppCommon.h first,
// then add any templates such as wrap or Exporter, then
// include Rcpp.h.
//
// It is assumed that Rcpp support is ALWAYS needed.
// Others (nClass interface, Eigen, cereal, TBB, and CppAD) are managed by flags.
//
// Note that aside from the sequencing needed for template purposes just stated,
// and for keeping simple the on-the-fly generated code,
// we attempt to make each header self-contained. It is hoped this practice
// will keep things a bit more sane and clear and avoid more complicated
// assumptions or schemes about order of includes.

//#ifndef NCOMPILER_OMNIBUS_FIRST_CPP_
// #define NCOMPILER_OMNIBUS_FIRST_CPP_

#include "nCompiler_omnibus_pre_Rcpp.h" // should always be redundant, but it is here to be clear

// We shall see if these two "first" files (_h and _cpp) are really needed or can be consolidated.

// Main RCPP include
#include <Rcpp.h>
// We will want to remove using namespace statements.
#ifdef NCOMPILER_USES_EIGEN
#include <RcppEigenWrap.h>
#endif
using namespace Rcpp;

 // I believe the next two are defensive, so that if for some reason
 // Rcpp is not in use but we code assuming it is with these macros appearing
 // they will just be replaced with nothing.
 // I think eventually we should be able to remove these because it should never be needed.
 #ifndef BEGIN_RCPP
   #define BEGIN_RCPP
 #endif

 #ifndef END_RCPP
   #define END_RCPP
 #endif

#ifdef NCOMPILER_USES_EIGEN
#include <nCompiler/ET_ext/ET_ext_post_Rcpp.h>
#include <nCompiler/ET_Rcpp_ext/ET_Rcpp_ext_post_Rcpp.h>
#endif

// dists (e.g. dmnorm_chol and its Eigen::Tensor wrapper) are template-only,
// so an unused one costs nothing beyond being parsed. NCOMPILER_USES_MVDISTS
// is unconditionally defined in cppDefs_nFunction.R/cppDefs_nClass.R for
// now; a future pass can set it only when generated code actually needs it.
#ifdef NCOMPILER_USES_MVDISTS
#include <nCompiler/dists/dists_post_Rcpp.h>
#endif


#ifdef NCOMPILER_USES_TBB
#include <nCompiler/parallel/nCompiler_TBB.h>
#endif

#include <Rmath.h>
#include <math.h>
#include <iostream>

#include <nCompiler/utils/utils_post_Rcpp.h>

#include "omnibus_fxns.h" // What everything should see or need.

#ifdef NCOMPILER_USES_CEREAL
#include <nCompiler/nC_cereal/nC_cereal_post_Rcpp.h>
#endif

#ifdef NCOMPILER_USES_NCLASS_INTERFACE
#include <nCompiler/nC_inter/nC_inter_post_Rcpp.h>
#include <nCompiler/nC_inter_Rcpp_ext/nC_inter_Rcpp_ext_post_Rcpp.h>
#endif

#ifdef NCOMPILER_USES_NCPPVEC
#include <nCompiler/nCppVec/nCppVec_post_Rcpp.h>
#endif

// Main Rinternals include
#ifndef R_NO_REMAP
#define R_NO_REMAP
#endif
#include <Rinternals.h>
// End Rinternals include


//


//#endif // NCOMPILER_OMNIBUS_FIRST_H_
