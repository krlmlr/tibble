# [<-.tbl_df supports subsetting with a logical matrix (#649)

    Code
      foo[m] <- 1
    Condition
      Error in `[<-`:
      ! Assigned data `1` must be compatible with existing data.
      i Error occurred for column `z`.
      Caused by error in `vec_assign()`:
      ! Can't convert <double> to <character>.

# dimnames of a logical matrix are ignored

    Code
      foo[m | TRUE]
    Condition
      Error in `vec_c()`:
      ! Can't combine `a` <integer> and `b` <character>.

---

    Code
      foo[m | TRUE] <- 0L
    Condition
      Error in `[<-`:
      ! Assigned data `0L` must be compatible with existing data.
      i Error occurred for column `b`.
      Caused by error in `vec_assign()`:
      ! Can't convert <integer> to <character>.

# logical matrix must be bare and have the right dimensions

    Code
      foo[matrix(1, 2, 2)]
    Condition
      Error in `foo[matrix(1, 2, 2)]`:
      ! Subscript `matrix(1, 2, 2)` is a matrix, it must be of type logical.

---

    Code
      foo[structure(matrix(TRUE, 2, 2), class = "foo")]
    Condition
      Error in `foo[structure(matrix(TRUE, 2, 2), class = "foo")]`:
      ! Subscript `structure(matrix(TRUE, 2, 2), class = "foo")` is a matrix, it must be of type logical.

---

    Code
      foo[matrix(TRUE, 1, 2)]
    Condition
      Error in `foo[matrix(TRUE, 1, 2)]`:
      ! Subscript `matrix(TRUE, 1, 2)` is a matrix, it must have the same dimensions as the input.

---

    Code
      foo[matrix(TRUE, 2, 3)] <- 1L
    Condition
      Error in `[<-`:
      ! Subscript `matrix(TRUE, 2, 3)` is a matrix, it must have the same dimensions as the input.

