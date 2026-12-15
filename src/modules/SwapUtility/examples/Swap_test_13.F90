!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Swap of indices and its inverse for ranks 2, 3 and 4

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE SwapUtility, ONLY: Swap
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: rank 2, swapping twice gives the input back
BLOCK
  REAL(DFP) :: b(2, 3)
  REAL(DFP), ALLOCATABLE :: a(:, :), c(:, :)
  INTEGER(I4B) :: ii
  b = RESHAPE([(REAL(ii, DFP), ii=1, 6)], [2, 3])
  CALL Swap(a, b, 2, 1)
  CALL Swap(c, a, 2, 1)
  CALL OK(ALL(SHAPE(c) .EQ. [2, 3]), "rank 2: shape")
  CALL OK(ALL(ABS(c - b) .LT. tol), "rank 2: round trip")
END BLOCK

! Test 2: rank 3, all six permutations.
! Dimension k of a runs along dimension perm(k) of b.
BLOCK
  REAL(DFP) :: b(2, 3, 4)
  REAL(DFP), ALLOCATABLE :: a(:, :, :), c(:, :, :)
  INTEGER(I4B) :: perm(3, 6), inv(3), s(3), ii, kk
  CHARACTER(1) :: label

  perm = RESHAPE([1, 2, 3, 1, 3, 2, 2, 1, 3, &
                  2, 3, 1, 3, 1, 2, 3, 2, 1], [3, 6])
  b = RESHAPE([(REAL(ii, DFP), ii=1, 24)], [2, 3, 4])
  s = SHAPE(b)

  DO ii = 1, 6
    WRITE (label, "(I1)") ii
    CALL Swap(a, b, perm(1, ii), perm(2, ii), perm(3, ii))
    CALL OK(ALL(SHAPE(a) .EQ. s(perm(:, ii))), &
            "rank 3: shape, permutation "//label)

    ! the inverse permutation gives b back
    DO kk = 1, 3
      inv(perm(kk, ii)) = kk
    END DO
    CALL Swap(c, a, inv(1), inv(2), inv(3))
    CALL OK(ALL(SHAPE(c) .EQ. s), &
            "rank 3: shape back, permutation "//label)
    CALL OK(ALL(ABS(c - b) .LT. tol), &
            "rank 3: round trip, permutation "//label)

    ! RESHAPE with ORDER = inv gives the same array
    CALL OK(ALL(ABS(RESHAPE(b, SHAPE(a), ORDER=inv) - a) .LT. tol), &
            "rank 3: same as RESHAPE, permutation "//label)
  END DO
END BLOCK

! Test 3: rank 4, a cyclic permutation and its inverse
BLOCK
  REAL(DFP) :: b(2, 3, 4, 5)
  REAL(DFP), ALLOCATABLE :: a(:, :, :, :), c(:, :, :, :)
  INTEGER(I4B) :: ii
  b = RESHAPE([(REAL(ii, DFP), ii=1, 120)], [2, 3, 4, 5])

  ! a(j, k, l, i) = b(i, j, k, l)
  CALL Swap(a, b, 2, 3, 4, 1)
  CALL OK(ALL(SHAPE(a) .EQ. [3, 4, 5, 2]), "rank 4: shape")
  CALL OK(ABS(a(3, 2, 4, 1) - b(1, 3, 2, 4)) .LT. tol, &
          "rank 4: a(3,2,4,1)")

  ! b(i, j, k, l) = a(j, k, l, i)
  CALL Swap(c, a, 4, 1, 2, 3)
  CALL OK(ALL(SHAPE(c) .EQ. [2, 3, 4, 5]), "rank 4: shape back")
  CALL OK(ALL(ABS(c - b) .LT. tol), "rank 4: round trip")
END BLOCK

! Test 4: a is reallocated when it has another shape
BLOCK
  REAL(DFP) :: b(2, 3)
  REAL(DFP), ALLOCATABLE :: a(:, :)
  b = 1.0_DFP
  ALLOCATE (a(7, 7))
  a = -1.0_DFP
  CALL Swap(a, b, 2, 1)
  CALL OK(ALL(SHAPE(a) .EQ. [3, 2]), "reallocated: shape")
  CALL OK(ALL(ABS(a - 1.0_DFP) .LT. tol), "reallocated: values")
END BLOCK

END PROGRAM main
