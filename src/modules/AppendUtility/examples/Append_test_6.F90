!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Append a scalar or a vector to a vector, including empty vectors

PROGRAM main
USE AppendUtility, ONLY: Append
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: append real scalars, starting from an unallocated vector
BLOCK
  REAL(DFP), ALLOCATABLE :: a(:)
  CALL Append(a, 1.5_DFP)
  CALL OK(SIZE(a) .EQ. 1, "real scalar, unallocated: size")
  CALL Append(a, -2.0_DFP)
  CALL OK(SIZE(a) .EQ. 2, "real scalar, allocated: size")
  CALL OK(ALL(ABS(a - [1.5_DFP, -2.0_DFP]) .LT. tol), &
          "real scalar: values")
END BLOCK

! Test 2: append real vectors, starting from an unallocated vector
BLOCK
  REAL(DFP), ALLOCATABLE :: a(:)
  CALL Append(a, [1.0_DFP, 2.0_DFP])
  CALL OK(SIZE(a) .EQ. 2, "real vector, unallocated: size")
  CALL Append(a, [3.0_DFP])
  CALL OK(SIZE(a) .EQ. 3, "real vector, allocated: size")
  CALL OK(ALL(ABS(a - [1.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
          "real vector: values")
END BLOCK

! Test 3: append a scalar to an allocated vector of size zero
BLOCK
  INTEGER(I4B), ALLOCATABLE :: a(:)
  REAL(DFP), ALLOCATABLE :: b(:)
  ALLOCATE (a(0), b(0))
  CALL Append(a, 7)
  CALL OK(SIZE(a) .EQ. 1, "int scalar, empty vector: size")
  CALL OK(a(1) .EQ. 7, "int scalar, empty vector: value")
  CALL Append(b, 7.0_DFP)
  CALL OK(SIZE(b) .EQ. 1, "real scalar, empty vector: size")
  CALL OK(ABS(b(1) - 7.0_DFP) .LT. tol, "real scalar, empty vector: value")
END BLOCK

! Test 4: appending an empty vector keeps the old values
BLOCK
  INTEGER(I4B), ALLOCATABLE :: a(:)
  REAL(DFP), ALLOCATABLE :: b(:)
  INTEGER(I4B) :: noInt(0)
  REAL(DFP) :: noReal(0)

  CALL Append(a, noInt)
  CALL OK(ALLOCATED(a), "int, empty entry: a is allocated")
  CALL OK(SIZE(a) .EQ. 0, "int, empty entry: size is zero")

  CALL Append(a, [4, 5])
  CALL Append(a, noInt)
  CALL OK(SIZE(a) .EQ. 2, "int, empty entry: size is unchanged")
  CALL OK(ALL(a .EQ. [4, 5]), "int, empty entry: values are unchanged")

  CALL Append(b, noReal)
  CALL OK(ALLOCATED(b), "real, empty entry: b is allocated")
  CALL OK(SIZE(b) .EQ. 0, "real, empty entry: size is zero")
END BLOCK
END PROGRAM main
