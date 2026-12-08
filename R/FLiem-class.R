#' @title S4 class \code{FLiem}
#'
#' @description The \code{FLiem} class stores the information relative to the implementation error model of the MSE.
#'
#' @slot method The method to berun, class `function`.
#' @slot args  Arguments to be used when `method` is called, class list.
#' @param .Object,obj An FLiem object.
#' @param i Iteration number or name, passed to `FLCore::iter()`.
#' @template Constructors
#' @docType class
#' @name FLiem-class
#' @rdname FLiem-class
#' @aliases FLiem-class

FLiem <- setClass("FLiem", contains = "mseCtrl")

#' @rdname FLiem-class
#' @param ... Further arguments passed to the initialize method.
#' @aliases FLiem FLiem-methods
setMethod("initialize", "FLiem",
    function(.Object, ...) {
      .Object <- callNextMethod(.Object, ...)
      .Object
    })

#' @rdname FLiem-class
setMethod("iter", signature(obj = "FLiem"),
  function(obj, i) {

  args(obj) <- lapply(obj@args, function(x) {
			if(is(x, "FLQuant")) FLCore::iter(x, i) else x
		})

	do.call(class(obj), list(obj))
})

#' @rdname FLiem-class
setMethod("iter", signature(obj = "NULL"),
  function(obj, i) {
    return(NULL)
  })
