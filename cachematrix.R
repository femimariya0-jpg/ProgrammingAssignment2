## The makeCacheMatrix() and cacheSolve() functions
## create and manage a special matrix object that stores
## a matrix and its cached inverse.

## Creates a special matrix object with functions to set and
## retrieve the matrix and its cached inverse.

makeCacheMatrix <- function(x = matrix()) {

  inverse <- NULL

  set <- function(y) {
    x <<- y
    inverse <<- NULL
  }

  get <- function() x

  setinverse <- function(value) {
    inverse <<- value
  }

  getinverse <- function() inverse

  list(set = set,
       get = get,
       setinverse = setinverse,
       getinverse = getinverse)
}


## Computes the inverse of a matrix or returns the cached inverse.

cacheSolve <- function(x, ...) {

  inverse <- x$getinverse()

  if (!is.null(inverse)) {
    message("getting cached data")
    return(inverse)
  }

  data <- x$get()
  inverse <- solve(data, ...)
  x$setinverse(inverse)

  return(inverse)
}
