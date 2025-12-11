## ============================================================
## HW5 Class and Methods
## ============================================================

setClass(
  "sparse_numeric",
  slots = c(
    value  = "numeric",
    pos    = "integer",
    length = "integer"
  )
)

setValidity("sparse_numeric", function(object) {
  v <- object@value
  p <- object@pos
  n <- object@length
  if (length(n) != 1L) return("length slot must be size 1")
  if (length(v) != length(p)) return("value and pos lengths differ")
  if (any(is.na(v)) || any(is.na(p)) || any(is.na(n))) return("slots contain NA")
  if (any(p < 1L | p > n)) return("positions out of range")
  if (any(duplicated(p))) return("duplicate positions")
  if (any(v == 0)) return("value contains zeros")
  if (length(p) > 1L && is.unsorted(p)) return("positions not sorted")
  TRUE
})

## Coercion: numeric -> sparse_numeric
setAs("numeric", "sparse_numeric", function(from) {
  nz <- which(from != 0)
  new("sparse_numeric",
      value  = from[nz],
      pos    = as.integer(nz),
      length = as.integer(length(from)))
})

## Coercion: sparse_numeric -> numeric
setAs("sparse_numeric", "numeric", function(from) {
  out <- numeric(from@length)
  if (length(from@pos) > 0L) out[from@pos] <- from@value
  out
})

.check_same_length <- function(x, y) {
  if (x@length != y@length) stop("lengths differ")
}

## ============================================================
## Arithmetic Generics
## ============================================================

setGeneric("sparse_add",  function(x, y, ...) standardGeneric("sparse_add"))
setGeneric("sparse_sub",  function(x, y, ...) standardGeneric("sparse_sub"))
setGeneric("sparse_mult", function(x, y, ...) standardGeneric("sparse_mult"))
setGeneric("sparse_crossprod", function(x, y, ...) standardGeneric("sparse_crossprod"))

## ADD
setMethod("sparse_add",
          c("sparse_numeric", "sparse_numeric"),
          function(x, y, ...) {
            .check_same_length(x, y)
            px <- x@pos; vx <- x@value
            py <- y@pos; vy <- y@value
            i <- j <- 1L
            pos_out <- integer(); value_out <- numeric()
            while (i <= length(px) && j <= length(py)) {
              if (px[i] == py[j]) {
                v <- vx[i] + vy[j]
                if (v != 0) {
                  pos_out  <- c(pos_out, px[i])
                  value_out <- c(value_out, v)
                }
                i <- i + 1L; j <- j + 1L
              } else if (px[i] < py[j]) {
                pos_out  <- c(pos_out, px[i])
                value_out <- c(value_out, vx[i])
                i <- i + 1L
              } else {
                pos_out  <- c(pos_out, py[j])
                value_out <- c(value_out, vy[j])
                j <- j + 1L
              }
            }
            if (i <= length(px)) {
              pos_out  <- c(pos_out, px[i:length(px)])
              value_out <- c(value_out, vx[i:length(vx)])
            }
            if (j <= length(py)) {
              pos_out  <- c(pos_out, py[j:length(py)])
              value_out <- c(value_out, vy[j:length(vy)])
            }
            new("sparse_numeric", value = value_out, pos = pos_out, length = x@length)
          })

## SUBTRACT
setMethod("sparse_sub",
          c("sparse_numeric", "sparse_numeric"),
          function(x, y, ...) {
            .check_same_length(x, y)
            px <- x@pos; vx <- x@value
            py <- y@pos; vy <- y@value
            i <- j <- 1L
            pos_out <- integer(); value_out <- numeric()
            while (i <= length(px) && j <= length(py)) {
              if (px[i] == py[j]) {
                v <- vx[i] - vy[j]
                if (v != 0) {
                  pos_out  <- c(pos_out, px[i])
                  value_out <- c(value_out, v)
                }
                i <- i + 1L; j <- j + 1L
              } else if (px[i] < py[j]) {
                pos_out  <- c(pos_out, px[i])
                value_out <- c(value_out, vx[i])
                i <- i + 1L
              } else {
                pos_out  <- c(pos_out, py[j])
                value_out <- c(value_out, -vy[j])
                j <- j + 1L
              }
            }
            if (i <= length(px)) {
              pos_out  <- c(pos_out, px[i:length(px)])
              value_out <- c(value_out, vx[i:length(vx)])
            }
            if (j <= length(py)) {
              pos_out  <- c(pos_out, py[j:length(py)])
              value_out <- c(value_out, -vy[j:length(vy)])
            }
            new("sparse_numeric", value = value_out, pos = pos_out, length = x@length)
          })

## MULTIPLY
setMethod("sparse_mult",
          c("sparse_numeric", "sparse_numeric"),
          function(x, y, ...) {
            .check_same_length(x, y)
            px <- x@pos; vx <- x@value
            py <- y@pos; vy <- y@value
            i <- j <- 1L
            pos_out <- integer(); value_out <- numeric()
            while (i <= length(px) && j <= length(py)) {
              if (px[i] == py[j]) {
                v <- vx[i] * vy[j]
                if (v != 0) {
                  pos_out  <- c(pos_out, px[i])
                  value_out <- c(value_out, v)
                }
                i <- i + 1L; j <- j + 1L
              } else if (px[i] < py[j]) {
                i <- i + 1L
              } else {
                j <- j + 1L
              }
            }
            new("sparse_numeric", value = value_out, pos = pos_out, length = x@length)
          })

## CROSSPROD
setMethod("sparse_crossprod",
          c("sparse_numeric", "sparse_numeric"),
          function(x, y, ...) {
            .check_same_length(x, y)
            px <- x@pos; vx <- x@value
            py <- y@pos; vy <- y@value
            i <- j <- 1L; acc <- 0
            while (i <= length(px) && j <= length(py)) {
              if (px[i] == py[j]) {
                acc <- acc + vx[i] * vy[j]
                i <- i + 1L; j <- j + 1L
              } else if (px[i] < py[j]) {
                i <- i + 1L
              } else {
                j <- j + 1L
              }
            }
            acc
          })

## Operator overloads
setMethod("+", c("sparse_numeric", "sparse_numeric"),
          function(e1, e2) sparse_add(e1, e2))

setMethod("-", c("sparse_numeric", "sparse_numeric"),
          function(e1, e2) sparse_sub(e1, e2))

setMethod("*", c("sparse_numeric", "sparse_numeric"),
          function(e1, e2) sparse_mult(e1, e2))

setMethod("show", "sparse_numeric", function(object) {
  cat("An object of class 'sparse_numeric'\n")
  cat("Length:", object@length, "\n")
  cat("Non-zero:", length(object@pos), "\n")
})

setMethod("plot",
          c("sparse_numeric", "sparse_numeric"),
          function(x, y, ...) {
            px <- x@pos; vx <- x@value
            py <- y@pos; vy <- y@value
            common <- intersect(px, py)
            if (!length(common)) {
              warning("No overlap")
              return()
            }
            ix <- match(common, px)
            iy <- match(common, py)
            plot(vx[ix], vy[iy], ...)
          })

setMethod("length", "sparse_numeric", function(x) x@length)

setMethod("coerce",
          c("numeric", "sparse_numeric"),
          function(from, to, strict = TRUE) {
            nz <- which(from != 0)
            new("sparse_numeric",
                value  = from[nz],
                pos    = as.integer(nz),
                length = as.integer(length(from)))
          })

setMethod("coerce",
          c("sparse_numeric", "numeric"),
          function(from, to, strict = TRUE) {
            out <- numeric(from@length)
            if (length(from@pos) > 0L) out[from@pos] <- from@value
            out
          })


## ============================================================
## HW6 New Methods: mean(), norm(), standardize()
## ============================================================

#' Mean of a sparse_numeric vector
#' @param x A sparse_numeric vector.
#' @return Mean (including zeros).
#' @export
setMethod("mean", "sparse_numeric", function(x, ...) {
  n <- x@length
  if (n == 0L) return(NA_real_)
  sum(x@value) / n
})
## keep the generic first, with NO roxygen above it
if (!isGeneric("norm")) {
  setGeneric("norm", function(x, ...) standardGeneric("norm"))
}

#' Norm of a sparse_numeric
#' @param x A sparse_numeric vector.
#' @return Euclidean norm.
#' @export
setMethod("norm", "sparse_numeric", function(x, ...) {
  sqrt(sum(x@value^2))
})


#' Standardize a sparse_numeric vector
#' @param x A sparse_numeric vector.
#' @return Standardized sparse_numeric.
#' @export
setGeneric("standardize", function(x, ...) standardGeneric("standardize"))

setMethod("standardize", "sparse_numeric", function(x, ...) {

  n <- x@length
  if (n < 2L) stop("need at least two elements")

  m <- sum(x@value) / n
  sum_sq <- sum(x@value^2)
  var <- (sum_sq - n*m^2) / (n - 1)
  if (var < 0) var <- 0
  s <- sqrt(var)
  if (s == 0) stop("sd = 0; cannot standardize")

  dense <- numeric(n)
  if (length(x@pos) > 0L) dense[x@pos] <- x@value

  dense_std <- (dense - m) / s
  as(dense_std, "sparse_numeric")
})
