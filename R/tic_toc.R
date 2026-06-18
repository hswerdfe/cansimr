library(glueDo)



#' Measure Code Execution Time (tic_toc)
#'
#' A debugging utility that clocks the execution time of a given block of code. 
#' It accepts either a raw R expression (using non-standard evaluation) or a 
#' character string representing an R expression.
#'
#' @param expr An unquoted R expression, a braced block of code, or a character 
#'   string containing R code to be evaluated.
#'
#' @return Invisibly returns the result of the evaluated expression.
#' @export
#'
#' @examples
#' # Timing a raw expression block
#' tic_toc({
#'   x <- runif(1e6)
#'   mean(x)
#' })
#'
#' # Timing a string expression
#' tic_toc("Sys.sleep(0.5); sum(1:100)")
#' 
#' # Capturing the output value while timing
#' result <- tic_toc(2 + 2)
#' print(result)
tic_toc <- function(expr) {
  # 1. Capture the input expression without evaluating it yet
  req_expr <- substitute(expr)
  
  # 2. If the user passed a string, parse it into an expression
  if (is.character(req_expr)) {
    req_expr <- parse(text = req_expr)
  }
  
  # 3. Start the clock
  tic <- Sys.time()
  
  # 4. Evaluate the expression in the parent environment
  out <- eval(req_expr, envir = parent.frame())
  
  # 5. Stop the clock and print the difference
  toc <- Sys.time()
  glue_message('took {toc - tic}')
  
  # 6. Invisibly return the output of the expression so it doesn't clutter,
  # but can still be assigned to a variable if needed.
  invisible(out)
}