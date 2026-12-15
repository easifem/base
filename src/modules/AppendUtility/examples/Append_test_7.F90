!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Join two or three inputs into a new vector

PROGRAM main
USE AppendUtility, ONLY: Append
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
INTEGER(I4B) :: noInt(0)
REAL(DFP) :: noReal(0)

! Test 1: join a real vector and a real scalar
BLOCK
  REAL(DFP), ALLOCATABLE :: c(:)
  CALL Append(c, [1.0_DFP, 2.0_DFP], 3.0_DFP)
  CALL OK(SIZE(c) .EQ. 3, "real vector and scalar: size")
  CALL OK(ALL(ABS(c - [1.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
          "real vector and scalar: values")

  ! the old values of c are not kept
  CALL Append(c, noReal, 9.0_DFP)
  CALL OK(SIZE(c) .EQ. 1, "real empty vector and scalar: size")
  CALL OK(ABS(c(1) - 9.0_DFP) .LT. tol, "real empty vector and scalar: value")
END BLOCK

! Test 2: join two real vectors
BLOCK
  REAL(DFP), ALLOCATABLE :: c(:)
  CALL Append(c, [1.0_DFP, 2.0_DFP], [3.0_DFP, 4.0_DFP])
  CALL OK(SIZE(c) .EQ. 4, "two real vectors: size")
  CALL OK(ALL(ABS(c - [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP]) .LT. tol), &
          "two real vectors: values")
END BLOCK

! Test 3: join two int vectors when one or both are empty
BLOCK
  INTEGER(I4B), ALLOCATABLE :: c(:)
  CALL Append(c, [1, 2], noInt)
  CALL OK(SIZE(c) .EQ. 2, "second vector empty: size")
  CALL OK(ALL(c .EQ. [1, 2]), "second vector empty: values")

  CALL Append(c, noInt, [3, 4, 5])
  CALL OK(SIZE(c) .EQ. 3, "first vector empty: size")
  CALL OK(ALL(c .EQ. [3, 4, 5]), "first vector empty: values")

  CALL Append(c, noInt, noInt)
  CALL OK(SIZE(c) .EQ. 0, "both vectors empty: size")
END BLOCK

! Test 4: int vector and scalar, the first vector is empty
BLOCK
  INTEGER(I4B), ALLOCATABLE :: c(:)
  CALL Append(c, noInt, 6)
  CALL OK(SIZE(c) .EQ. 1, "int empty vector and scalar: size")
  CALL OK(c(1) .EQ. 6, "int empty vector and scalar: value")
END BLOCK

! Test 5: join three int vectors, the result is [a, b, c]
BLOCK
  INTEGER(I4B), ALLOCATABLE :: d(:)
  CALL Append(D=d, A=[1, 2], B=[3], C=[4, 5, 6])
  CALL OK(SIZE(d) .EQ. 6, "three int vectors: size")
  CALL OK(ALL(d .EQ. [1, 2, 3, 4, 5, 6]), "three int vectors: values")

  CALL Append(D=d, A=[1, 2], B=noInt, C=[4, 5, 6])
  CALL OK(SIZE(d) .EQ. 5, "three int vectors, b empty: size")
  CALL OK(ALL(d .EQ. [1, 2, 4, 5, 6]), "three int vectors, b empty: values")

  CALL Append(D=d, A=noInt, B=noInt, C=noInt)
  CALL OK(SIZE(d) .EQ. 0, "three int vectors, all empty: size")
END BLOCK

! Test 6: join three real vectors, the result is [a, b, c]
BLOCK
  REAL(DFP), ALLOCATABLE :: d(:)
  CALL Append(D=d, A=[1.0_DFP], B=[2.0_DFP, 3.0_DFP], C=[4.0_DFP])
  CALL OK(SIZE(d) .EQ. 4, "three real vectors: size")
  CALL OK(ALL(ABS(d - [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP]) .LT. tol), &
          "three real vectors: values")
END BLOCK
END PROGRAM main
