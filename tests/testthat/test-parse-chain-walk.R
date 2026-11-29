# The parse-tree walk visits the precedence-chain nodes (logical_or_expression
# ... primary_expression) without running the statement handlers on them; the
# normalized model must be what it was.
test_that("normalized expressions are unchanged by the chain fast path", {
  .n <- function(x) rxNorm(paste0(x, "\nd/dt(z) = -k*z"))
  expect_equal(.n("y = (a + b)*c^2 - -d"), "y=(a+b)*c^2--d;\nd/dt(z)=-k*z;\n")
  expect_equal(
    .n("y = exp(a)*max(b, c + exp(d))/(1 + sqrt(e))"),
    "y=exp(a)*max(b,c+exp(d))/(1+sqrt(e));\nd/dt(z)=-k*z;\n"
  )
  expect_equal(.n("y = ifelse(a > b, (c), -(d))"), "y=ifelse(a>b,(c),-(d));\nd/dt(z)=-k*z;\n")
  expect_equal(
    .n("if ((a > b) && !(c == 1)) { y = a } else { y = b %% 2 }"),
    "if ((a>b)&&!(c==1)){\ny=a;\n}\nelse {\ny=b%%2;\n}\nd/dt(z)=-k*z;\n"
  )
  expect_equal(
    .n("y = lag(x, 1) + diff(a) + (THETA[1] + ETA[1])"),
    "y=lag(x,1)+diff(a)+(THETA[1]+ETA[1]);\nd/dt(z)=-k*z;\n"
  )
  expect_equal(.n("y = -a^-b + (+c)"), "y=-a^-b+(+c);\nd/dt(z)=-k*z;\n")
})

test_that("a function call nested in arguments is still a function", {
  mv <- rxModelVars("y = exp(max(a, exp(b)))\nd/dt(z) = -y*z")
  expect_equal(sort(mv$params), c("a", "b"))
  expect_equal(mv$lhs, "y")
})
