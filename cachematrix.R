# Stores a matrix and its cached inverse
makeCacheMatrix <- function(x = matrix()) {
        inv <- NULL                          # no inverse yet
        set <- function(y) {                 # change the matrix
                x <<- y
                inv <<- NULL                 # forget the old inverse
        }
        get <- function() x                  # return the matrix
        setinverse <- function(inverse) inv <<- inverse   # save inverse
        getinverse <- function() inv         # return saved inverse
        list(set = set, get = get,
             setinverse = setinverse,
             getinverse = getinverse)
}

# Gets the inverse: from the cache if saved, otherwise calculates it
cacheSolve <- function(x, ...) {
        inv <- x$getinverse()
        if (!is.null(inv)) {
                message("getting cached data")
                return(inv)
        }
        inv <- solve(x$get(), ...)
        x$setinverse(inv)
        inv
}
