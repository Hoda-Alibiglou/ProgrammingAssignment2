## Put comments here that give an overall description of what your
## functions do
###set the value of the matrix

###get the value of the matrix

###set the value of the mean

###get the value of the mean

## Write a short comment describing this function

makeCacheMatrix <- function(x = matrix()) {
    cachedInverse<-NULL
    set<-function(y) {
        x<<-y
        cachedInverse<<-NULL
    }
    get<-function() x
    setInverse<-function(Inverse) cachedInverse<<-Inverse
    getInverse<-function() cachedInverse
    list(set=set, get=get,
         setInverse=setInverse,
         getInverse=getInverse)
}


## Write a short comment describing this function
###This function computes the inverse of the special "matrix" returned 
###by makeCacheMatrix above
cacheSolve <- function(x, ...) {
    invFunc<-x$getInverse()
    if(!is.null(invFunc)){
        message("getting cached data")
        return(invFunc)
    }
    data<- x$get()
    invFunc<-solve(data, ...)
    x$setInverse(invFunc)
    invFunc
}
#### Return a matrix that is the inverse of 'x'
