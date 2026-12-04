# These two functions cache the inverse of a matrix so we don't have to recompute it every time. 
# Inverting big matrices is slow, so if the matrix hasn't changed we just reuse the saved result.

# makeCacheMatrix builds a special "matrix" that's really a list of functions: set, get, setinverse and getinverse. 
# It holds onto the matrix and its cached inverse.

makeCacheMatrix <- function(x = matrix()) {
  inv <- NULL
  
  set <- function(y) {
    x <<- y
    inv <<- NULL   # new matrix, so the old inverse is no good
  }
  
  get <- function() x
  
  setinverse <- function(inverse) inv <<- inverse
  
  getinverse <- function() inv
  
  list(set = set, get = get,
       setinverse = setinverse,
       getinverse = getinverse)
}


# cacheSolve gives back the inverse of the matrix made by makeCacheMatrix.
# If the inverse is already cached it returns that (with a message), otherwise it works it out with solve(), saves it, and returns it.
# (Assumes the matrix is invertible.)

cacheSolve <- function(x, ...) {
  ## Return a matrix that is the inverse of 'x'
  inv <- x$getinverse()
  
  if (!is.null(inv)) {
    message("getting cached data")
    return(inv)
  }
  
  mat <- x$get()
  inv <- solve(mat, ...)
  x$setinverse(inv)
  inv
}
