# output test

    Code
      tibble(a = 1, a = 1)
    Condition
      Error in `tibble()`:
      ! Column name `a` must not be duplicated.
      Use `.name_repair` to specify repair.
      Caused by error in `repaired_names()`:
      ! Names must be unique.
      x These names are duplicated:
        * "a" at locations 1 and 2.
    Code
      tibble(a = new_environment())
    Condition
      Error in `tibble()`:
      ! All columns in a tibble must be vectors.
      x Column `a` is an environment.
    Code
      tibble(a = 1, b = 2:3, c = 4:6, d = 7:10)
    Condition
      Error in `tibble()`:
      ! Tibble columns must have compatible sizes.
      * Size 2: Existing data.
      * Size 3: Column `c`.
      i Only values of size one are recycled.
    Code
      tibble(a = 1:3, .rows = c(1L, 5L))
    Condition
      Error in `tibble()`:
      ! `.rows` must be `NULL` or a single nonnegative whole number smaller than 2^31.
      x `.rows` is of class <integer> and length 2.
    Code
      tibble(a = 1:3, .rows = 1.5)
    Condition
      Error in `tibble()`:
      ! `.rows` must be `NULL` or a single nonnegative whole number smaller than 2^31.
      x `.rows` is 1.5.
    Code
      tibble(.rows = -1)
    Condition
      Error in `tibble()`:
      ! `.rows` must be `NULL` or a single nonnegative whole number smaller than 2^31.
      x `.rows` is -1.
    Code
      tibble(a = 1, .rows = -1)
    Condition
      Error in `tibble()`:
      ! `.rows` must be `NULL` or a single nonnegative whole number smaller than 2^31.
      x `.rows` is -1.
    Code
      tibble(a = 1, .rows = NA_integer_)
    Condition
      Error in `tibble()`:
      ! `.rows` must be `NULL` or a single nonnegative whole number smaller than 2^31.
      x `.rows` is NA_integer_.
    Code
      tibble(.rows = NA_real_)
    Condition
      Error in `tibble()`:
      ! `.rows` must be `NULL` or a single nonnegative whole number smaller than 2^31.
      x `.rows` is NA_real_.
    Code
      tibble(a = 1, .rows = integer())
    Condition
      Error in `tibble()`:
      ! `.rows` must be `NULL` or a single nonnegative whole number smaller than 2^31.
      x `.rows` is of class <integer> and length 0.
    Code
      tibble(.rows = 2^31)
    Condition
      Error in `tibble()`:
      ! `.rows` must be `NULL` or a single nonnegative whole number smaller than 2^31.
      x `.rows` is 2147483648.
    Code
      tibble(a = 1, .rows = 2^31)
    Condition
      Error in `tibble()`:
      ! `.rows` must be `NULL` or a single nonnegative whole number smaller than 2^31.
      x `.rows` is 2147483648.
    Code
      tibble(a = 1, .rows = Inf)
    Condition
      Error in `tibble()`:
      ! `.rows` must be `NULL` or a single nonnegative whole number smaller than 2^31.
      x `.rows` is Inf.

# `.rows` of the wrong length or `NA` is rejected for any atomic type

    Code
      tibble(.rows = NA)
    Condition
      Error in `tibble()`:
      ! `.rows` must be `NULL` or a single nonnegative whole number smaller than 2^31.
      x `.rows` is NA.
    Code
      tibble(a = 1, .rows = NA)
    Condition
      Error in `tibble()`:
      ! `.rows` must be `NULL` or a single nonnegative whole number smaller than 2^31.
      x `.rows` is NA.
    Code
      tibble(a = 1:3, .rows = NA_character_)
    Condition
      Error in `tibble()`:
      ! `.rows` must be `NULL` or a single nonnegative whole number smaller than 2^31.
      x `.rows` is NA_character_.
    Code
      tibble(a = 1:3, .rows = logical())
    Condition
      Error in `tibble()`:
      ! `.rows` must be `NULL` or a single nonnegative whole number smaller than 2^31.
      x `.rows` is of class <logical> and length 0.
    Code
      tibble(a = 1:3, .rows = c(TRUE, TRUE))
    Condition
      Error in `tibble()`:
      ! `.rows` must be `NULL` or a single nonnegative whole number smaller than 2^31.
      x `.rows` is of class <logical> and length 2.
    Code
      tibble(a = 1:3, .rows = character())
    Condition
      Error in `tibble()`:
      ! `.rows` must be `NULL` or a single nonnegative whole number smaller than 2^31.
      x `.rows` is of class <character> and length 0.
    Code
      tibble(.rows = seq(0.5, 60, by = 0.37))
    Condition
      Error in `tibble()`:
      ! `.rows` must be `NULL` or a single nonnegative whole number smaller than 2^31.
      x `.rows` is of class <numeric> and length 161.

