#' Record and restore a random state
#'
#' The aim of this function is to record, manipulate and restore a random state.
#'
#' @param seed seed argument to set.seed(), typically a number. Additional options: NULL = no seed is set, but return includes function for restoring random seed. FALSE = function does nothing, i.e. neither seed is changed, nor does the returned function do anything.
#'
#' @details This function is intended for two (not mutually exclusive) tasks:
#'
#' a) record the current random state.
#'
#' b) change the current random state in a way that the previous state can be restored.
#'
#' @return a list with information about the random state after function execution, as well as a function to restore the previous state before the function execution.
#' @seealso [simulateResiduals]
#' @export
#' @example inst/examples/getRandomStateHelp.R
#' @author Florian Hartig
#'
getRandomState <- function(seed = NULL){

  force(seed) # before the state is recorded, because seed can be drawn from it, e.g. sample.int()

  # better to explicitly access the global RS?
  # current = get(".Random.seed", .GlobalEnv, ifnotfound = NULL)

  current = mget(".Random.seed", envir = .GlobalEnv, ifnotfound = list(NULL))[[1]]

  if(!is.null(seed) && is.logical(seed) && seed == FALSE){
    restoreCurrent <- function(){}
  }else{
    restoreCurrent <- function(){
      if(is.null(current)) rm(".Random.seed", envir = .GlobalEnv) else assign(".Random.seed", current , envir = .GlobalEnv)
    }
  }

  # setting seed
  if(is.numeric(seed)) set.seed(seed)

  # ensuring that RNG has been initialized; fixes #630 (runif() after set.seed() shifted the stream in fresh sessions)
  if (is.null(current) && !is.numeric(seed)) runif(1)

  randomState = list(seed, state = get(".Random.seed", globalenv()), kind = RNGkind(), restoreCurrent = restoreCurrent)
  return(randomState)
}

