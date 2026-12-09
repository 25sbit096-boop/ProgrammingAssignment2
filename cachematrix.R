## Put comments here that give an overall description of what your
## functions do
##
## makeCacheMatrix creates a special "matrix" object that can cache its
## inverse, and cacheSolve computes or retrieves the cached inverse of that
## special matrix object.

## Write a short comment describing this function
##
## Creates a list of getter/setter functions to store a square invertible
## matrix 'x' and cache its computed inverse 'inv' across environments.

makeCacheMatrix <- function(x = matrix()) {
    inv <- NULL

    set <- function(y) {
        x <<- y
        inv <<- NULL
    }

    get <- function() x

    setinverse <- function(inverse) inv <<- inverse

    getinverse <- function() inv

    list(
        set = set,
        get = get,
        setinverse = setinverse,
        getinverse = getinverse
    )
}


## Write a short comment describing this function
##
## Computes the inverse of the special matrix returned by makeCacheMatrix.
## If the inverse has already been calculated and the matrix has not changed,
## it retrieves the cached inverse instead of recomputing it.

cacheSolve <- function(x, ...) {
    ## Return a matrix that is the inverse of 'x'
    inv <- x$getinverse()

    if (!is.null(inv)) {
        message("getting cached data")
        return(inv)
    }

    data <- x$get()
    inv <- solve(data, ...)
    x$setinverse(inv)
    inv
}
