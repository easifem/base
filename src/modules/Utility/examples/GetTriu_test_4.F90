!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Get and set a triangle as a vector without the argument flate

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TriagUtility, ONLY: GetTril
USE TriagUtility, ONLY: GetTriu
USE TriagUtility, ONLY: SetTril
USE TriagUtility, ONLY: SetTriu
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
INTEGER(I4B) :: a(3, 3), i, j
REAL(DFP) :: b(3, 3)

DO j = 1, 3
  DO i = 1, 3
    a(i, j) = 10 * i + j
  END DO
END DO
b = REAL(a, DFP)

! Test 1: a vector lu gives the triangle as a vector
BLOCK
  INTEGER(I4B), ALLOCATABLE :: v(:)

  CALL GetTriu(A=a, lu=v)
  CALL OK(SIZE(v) .EQ. 6_I4B, "GetTriu, vector: size")
  CALL OK(ALL(v .EQ. [11, 22, 33, 12, 23, 13]), "GetTriu, vector")

  CALL GetTril(A=a, diagNo=-1_I4B, lu=v)
  CALL OK(SIZE(v) .EQ. 3_I4B, "GetTril, vector: size")
  CALL OK(ALL(v .EQ. [21, 32, 31]), "GetTril, vector")
END BLOCK

! Test 2: a matrix lu gives the triangle as a matrix
BLOCK
  INTEGER(I4B) :: lu(3, 3)

  CALL GetTriu(A=a, lu=lu)
  CALL OK(ALL(lu(1, :) .EQ. [11, 12, 13]), "GetTriu, matrix: row 1")
  CALL OK(ALL(lu(3, :) .EQ. [0, 0, 33]), "GetTriu, matrix: row 3")
END BLOCK

! Test 3: get both parts of a real matrix and set them again
BLOCK
  REAL(DFP) :: c(3, 3)
  REAL(DFP), ALLOCATABLE :: u(:), l(:)

  CALL GetTriu(A=b, lu=u)
  CALL GetTril(A=b, diagNo=-1_I4B, lu=l)

  c = 0.0_DFP
  CALL SetTriu(A=c, lu=u)
  CALL SetTril(A=c, lu=l, diagNo=-1_I4B)
  CALL OK(ALL(ABS(c - b) .LT. tol), "SetTriu and SetTril, real")
END BLOCK

! Test 4: the old calls still work, the value of flate has no effect
BLOCK
  INTEGER(I4B), ALLOCATABLE :: v(:), w(:)

  CALL GetTriu(A=a, lu=v)
  CALL GetTriu(a, .FALSE., 0_I4B, w)
  CALL OK(SIZE(v) .EQ. SIZE(w), "GetTriu with flate: size")
  CALL OK(ALL(v .EQ. w), "GetTriu with flate")
END BLOCK

END PROGRAM main
