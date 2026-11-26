# Dense matrices

```scheme
(import :clan/matrix)
```

An I-by-J matrix is a flat vector of I rows with J entries per row. Rows, columns,
and vector positions are zero-based.

## Elements

```scheme
(Mpos I J i j) => :integer
(Mref I J M i j) => :t
(Mset! I J M i j value)
(Mref-set! I J M i j value)
```

The position of row `i`, column `j` is `(+ (* J i) j)`. The two setters write the
same element.

## Zero and identity

```scheme
(matrix0 I J) => :vector
(matrix1 I) => :vector
```

Allocate a zero-filled rectangular matrix or an I-by-I identity matrix.

## Arithmetic

```scheme
(matrix+ (A : :vector) (B : :vector)) => :vector
(matrix-scale k (M : :vector)) => :vector
(matrix* I J K A B) => :vector
(matrix-expt I A n) => :vector
```

Add matrices of the same shape, scale each entry, multiply I-by-J and J-by-K
matrices, or raise a square matrix to a nonnegative integer power. Power zero
returns the identity.

```scheme
(matrix* 1 3 1 #(2 3 4) #(1 2 3)) ;; => #(20)
```

## generic-expt

```scheme
(generic-expt (composer : :procedure) function iterations seed) => :t
```

Uses repeated squaring with an associative binary operation. For a nonnegative
integer exponent N this composes N copies of `function` onto `seed`.
