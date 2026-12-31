# a Derivative(linCmtB()) node text for the linCmtB() translation cache tests
.lcNode <- function(vol = "v", sub = "") {
  paste0(
    "Derivative(linCmtB(rx__PTR__,t,1,1,0,-1,-1,1,cl,",
    vol,
    ",0,0,0,0,0),cl",
    sub,
    ")"
  )
}
