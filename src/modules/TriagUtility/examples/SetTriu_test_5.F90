!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: SetTriu and SetTril set the triangle of an integer matrix
!   to a scalar

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT8
USE GlobalData, ONLY: INT64
USE Test_Method, ONLY: OK
USE TriagUtility, ONLY: SetTril
USE TriagUtility, ONLY: SetTriu
IMPLICIT NONE

! Test 1: upper triangle of an INTEGER(I4B) matrix
BLOCK
  INTEGER(I4B) :: a(3, 3)
  a = 0
  CALL SetTriu(A=a, val=1_I4B)
  CALL OK(ALL(a(1, :) .EQ. [1, 1, 1]), "SetTriu: row 1")
  CALL OK(ALL(a(2, :) .EQ. [0, 1, 1]), "SetTriu: row 2")
  CALL OK(ALL(a(3, :) .EQ. [0, 0, 1]), "SetTriu: row 3")
END BLOCK

! Test 2: lower triangle with diagNo = -1, positional arguments
BLOCK
  INTEGER(I4B) :: a(3, 4)
  a = 0
  CALL SetTril(a, 7_I4B, -1_I4B)
  CALL OK(ALL(a(1, :) .EQ. [0, 0, 0, 0]), "SetTril: row 1")
  CALL OK(ALL(a(2, :) .EQ. [7, 0, 0, 0]), "SetTril: row 2")
  CALL OK(ALL(a(3, :) .EQ. [7, 7, 0, 0]), "SetTril: row 3")
END BLOCK

! Test 3: INT8 and INT64, diagNo outside the matrix
BLOCK
  INTEGER(INT8) :: b(2, 2)
  INTEGER(INT64) :: c(2, 2)
  b = 0_INT8
  CALL SetTriu(A=b, val=3_INT8, diagNo=5_I4B)
  CALL OK(ALL(b .EQ. 0_INT8), "INT8: empty triangle")
  c = 0_INT64
  CALL SetTril(A=c, val=4_INT64, diagNo=5_I4B)
  CALL OK(ALL(c .EQ. 4_INT64), "INT64: whole matrix")
END BLOCK

END PROGRAM main
