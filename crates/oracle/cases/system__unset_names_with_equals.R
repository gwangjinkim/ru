# getenv() finds the variable "A=B" in the entry "A=B=x", but unsetenv() refuses that name.
Sys.setenv(RY_EQ = "B=x", RY_ONE = "1")
Sys.unsetenv(c("RY_EQ=B", "RY_ONE=2", "", "RY_ABSENT"))
Sys.getenv("RY_EQ")
Sys.unsetenv("RY_EQ")
Sys.getenv("RY_EQ", NA)
Sys.setenv(RY_A = "B=x")
print(Sys.unsetenv("RY_A=B"))
print(Sys.unsetenv(c("RY_A=B", "RY_A")))
