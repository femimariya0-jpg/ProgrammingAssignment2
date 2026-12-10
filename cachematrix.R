## This function creates a special matrix object
## that stores a matrix and its cached inverse.

## Creates a matrix object with functions to set and get
## the matrix and its cached inverse.

makeCacheMatrix <- function(x = matrix()) {  
  m <- NULL

  set <- function(y) {
    x <<- y
    m <<- NULL
}
get <- function() x

  setsolve <- function(solve) m <<- solve

  getsolve <- function() m

  list(set = set,
       get = get,
       setsolve = setsolve,
       getsolve = getsolve)                                           
}

## Computes the inverse of a matrix or returns the cached inverse.

cacheSolve <- function(x, ...) {
  m <- x$getsolve()

  if (!is.null(m)) {
    message("getting cached data")
    return(m)
  }

  data <- x$get()
  m <- solve(data, ...)
  x$setsolve(m)

  m
}
