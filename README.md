#################Programming Assignment 2: Lexical Scoping;

############Function Definition
## Creates a function named makeCacheMatrix.

##It takes one argument:

###x → a matrix (defaults to an empty matrix if not provided).

#############Internal Variable
##j will store the cached inverse of the matrix.

##Initially set to NULL (meaning no inverse has been calculated yet).

##############set Function
##Replaces the matrix with a new matrix y.

##<<- means assign in the parent environment (important for closures).

##When a new matrix is set:

##The cached inverse j is reset to NULL

##Because the old inverse is no longer valid

#############get Function
#Returns the current matrix x.

##############setInverse Function
#Stores the computed inverse in j.

##############getInverse Function
#Returns the cached inverse (if it exists).

#If no inverse has been stored yet, it returns NULL.

################Return Value
#The function returns a list of functions, which act like methods:

#set() → set a new matrix

#get() → get the matrix

#setInverse() → store inverse

#getInverse() → retrieve inverse

makeCacheMatrix <- function(x = matrix()) {
  j <- NULL
  set <- function(y){
    x <<- y
    j <<- NULL
  }
  get <- function()x
  setInverse <- function(inverse) j <<- inverse
  getInverse <- function() j 
  list(set = set, get = get, 
       setInverse = setInverse, 
       getInverse = getInverse)
}


##########Now:

###First call : computes inverse

###Later calls : returns cached result

cacheSolve <- function(x, ...) {
  inverse <- x$getInverse()
  if(!is.null(inverse)) {
    message("getting cached inverse")
    return(inverse)
  }
  
  data <- x$get()
  inverse <- solve(data, ...)
  x$setInverse(inverse)
  inverse
}
