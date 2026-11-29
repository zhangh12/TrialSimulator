
## Return the private members of an R6 object.
##
## R6 has no visibility between public and private. Members that are used
## by other classes of this package but should not be seen by users are
## kept private, and accessed through this function only, so that all such
## accesses can be found by searching for private_of.
##
## .__enclos_env__ is the environment that methods of a portable R6 object
## are enclosed in. R6 itself relies on it, e.g., in clone().
private_of <- function(object){
  stopifnot(inherits(object, 'R6'))
  object$.__enclos_env__$private
}
