!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Append with a mask, for real vectors and empty vectors

PROGRAM main
USE AppendUtility, ONLY: Append
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

LOGICAL(LGT), PARAMETER :: yes = .TRUE., no = .FALSE.
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
INTEGER(I4B) :: noInt(0)
LOGICAL(LGT) :: noMask(0)

! Test 1: masked scalar
BLOCK
  REAL(DFP), ALLOCATABLE :: a(:)
  INTEGER(I4B), ALLOCATABLE :: b(:)

  CALL Append(a, 1.0_DFP, mask=no)
  CALL OK(ALLOCATED(a), "real scalar, mask false: a is allocated")
  CALL OK(SIZE(a) .EQ. 0, "real scalar, mask false: size is zero")

  CALL Append(a, 1.0_DFP, mask=yes)
  CALL Append(a, 2.0_DFP, mask=no)
  CALL Append(a, 3.0_DFP, mask=yes)
  CALL OK(SIZE(a) .EQ. 2, "real scalar, mask: size")
  CALL OK(ALL(ABS(a - [1.0_DFP, 3.0_DFP]) .LT. tol), &
          "real scalar, mask: values")

  CALL Append(b, 1, mask=no)
  CALL OK(ALLOCATED(b), "int scalar, mask false: b is allocated")
  CALL OK(SIZE(b) .EQ. 0, "int scalar, mask false: size is zero")
END BLOCK

! Test 2: join a real vector and a masked real scalar
BLOCK
  REAL(DFP), ALLOCATABLE :: c(:)
  CALL Append(c, [1.0_DFP, 2.0_DFP], 3.0_DFP, mask=yes)
  CALL OK(SIZE(c) .EQ. 3, "real vector and scalar, mask true: size")
  CALL OK(ALL(ABS(c - [1.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
          "real vector and scalar, mask true: values")

  CALL Append(c, [1.0_DFP, 2.0_DFP], 3.0_DFP, mask=no)
  CALL OK(SIZE(c) .EQ. 2, "real vector and scalar, mask false: size")
  CALL OK(ALL(ABS(c - [1.0_DFP, 2.0_DFP]) .LT. tol), &
          "real vector and scalar, mask false: values")
END BLOCK

! Test 3: the first vector is empty
BLOCK
  INTEGER(I4B), ALLOCATABLE :: c(:)
  CALL Append(c, noInt, 3, mask=yes)
  CALL OK(SIZE(c) .EQ. 1, "empty vector and scalar, mask true: size")
  CALL OK(c(1) .EQ. 3, "empty vector and scalar, mask true: value")

  CALL Append(c, noInt, 3, mask=no)
  CALL OK(SIZE(c) .EQ. 0, "empty vector and scalar, mask false: size")
END BLOCK

! Test 4: append the masked entries of a real vector
BLOCK
  REAL(DFP), ALLOCATABLE :: a(:)
  REAL(DFP) :: entries(3)
  entries = [1.0_DFP, 2.0_DFP, 3.0_DFP]

  CALL Append(a, entries, mask=[no, no, no])
  CALL OK(ALLOCATED(a), "real vector, mask false: a is allocated")
  CALL OK(SIZE(a) .EQ. 0, "real vector, mask false: size is zero")

  CALL Append(a, entries, mask=[yes, no, yes])
  CALL OK(SIZE(a) .EQ. 2, "real vector, mask: size")
  CALL OK(ALL(ABS(a - [1.0_DFP, 3.0_DFP]) .LT. tol), &
          "real vector, mask: values")

  CALL Append(a, entries, mask=[no, yes, no])
  CALL OK(SIZE(a) .EQ. 3, "real vector, second mask: size")
  CALL OK(ALL(ABS(a - [1.0_DFP, 3.0_DFP, 2.0_DFP]) .LT. tol), &
          "real vector, second mask: values")
END BLOCK

! Test 5: join a real vector and the masked entries of another one
BLOCK
  REAL(DFP), ALLOCATABLE :: c(:)
  REAL(DFP) :: a(2), b(3)
  a = [1.0_DFP, 2.0_DFP]
  b = [3.0_DFP, 4.0_DFP, 5.0_DFP]

  CALL Append(c, a, b, mask=[no, yes, yes])
  CALL OK(SIZE(c) .EQ. 4, "two real vectors, mask: size")
  CALL OK(ALL(ABS(c - [1.0_DFP, 2.0_DFP, 4.0_DFP, 5.0_DFP]) .LT. tol), &
          "two real vectors, mask: values")

  CALL Append(c, a, b, mask=[no, no, no])
  CALL OK(SIZE(c) .EQ. 2, "two real vectors, mask false: size")
  CALL OK(ALL(ABS(c - a) .LT. tol), "two real vectors, mask false: values")
END BLOCK

! Test 6: masked append with empty int vectors
BLOCK
  INTEGER(I4B), ALLOCATABLE :: a(:), c(:)

  CALL Append(a, noInt, mask=noMask)
  CALL OK(ALLOCATED(a), "empty entry: a is allocated")
  CALL OK(SIZE(a) .EQ. 0, "empty entry: size is zero")

  CALL Append(c, noInt, [3, 4], mask=[no, yes])
  CALL OK(SIZE(c) .EQ. 1, "first vector empty: size")
  CALL OK(c(1) .EQ. 4, "first vector empty: value")

  CALL Append(c, noInt, [3, 4], mask=[no, no])
  CALL OK(SIZE(c) .EQ. 0, "first vector empty, mask false: size")

  CALL Append(c, [1, 2], noInt, mask=noMask)
  CALL OK(SIZE(c) .EQ. 2, "second vector empty: size")
  CALL OK(ALL(c .EQ. [1, 2]), "second vector empty: values")

  CALL Append(c, noInt, noInt, mask=noMask)
  CALL OK(SIZE(c) .EQ. 0, "both vectors empty: size")
END BLOCK
END PROGRAM main
