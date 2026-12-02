## two functions, one caches a matrix and one returns it's cached inverse or 
## calculates an inverse and caches it.

## takes a matrix as an arg, defines the set function which superassigns y to x,
## also sets inv to null to overwrite the version in parent env.
## get function lets x get scoped to parent so the second function can 
## grab it later, same for getinverse; setinverse recieves a solved inverse,
## labels it as inv and actually stores it in the cache and finally; returns a 
## list so we can pull functions by name as well as stop lifetime expiry of 
## cache.
 

makeCacheMatrix <- function(x = matrix()) {
  inv <- NULL
  set <- function(y) {
    x <<- y
    inv <<- NULL
  }
    get <- function() x
    setinverse <- function (inverted) inv <<- inverted
    getinverse <- function() inv
    list(set=set, get=get, setinverse=setinverse, getinverse=getinverse)
}


## takes whatever args the regular solve() needs as args, pulls inv from cache. 
## if inv isn't real, tells you there's no cache, calcs the inverse, stores it 
## in the cache, and  returns it. if the cache has inv already calced, tells you
## so and hard returns the inverse, skipping the calculations step.


cacheSolve <- function(x, ...) {
  inv <- x$getinverse()
  if (is.null(inv)) {
    message ("no cache :(")
  }
  if (!is.null(inv)){
    message ("getting cached data!")
    return(inv)
  }
  data <- x$get()
  inv <- solve(data, ...)
  x$setinverse(inv)
  inv
}
