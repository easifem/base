!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: GetTriu and GetTril take (A, lu, diagNo), as SetTriu does

PROGRAM main
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TriagUtility, ONLY: GetTril
USE TriagUtility, ONLY: GetTriu
IMPLICIT NONE

INTEGER(I4B) :: a(3, 3), i, j

DO j = 1, 3
  DO i = 1, 3
    a(i, j) = 10 * i + j
  END DO
END DO

! Test 1: positional call without diagNo
BLOCK
  INTEGER(I4B) :: lu(3, 3)
  CALL GetTriu(a, lu)
  CALL OK(ALL(lu(2, :) .EQ. [0, 22, 23]), "GetTriu(a, lu)")
  CALL GetTril(a, lu)
  CALL OK(ALL(lu(2, :) .EQ. [21, 22, 0]), "GetTril(a, lu)")
END BLOCK

! Test 2: positional call with diagNo
BLOCK
  INTEGER(I4B) :: lu(3, 3)
  CALL GetTriu(a, lu, 1_I4B)
  CALL OK(ALL(lu(1, :) .EQ. [0, 12, 13]), "GetTriu(a, lu, 1)")
  CALL OK(ALL(lu(3, :) .EQ. 0), "GetTriu(a, lu, 1): row 3")
  CALL GetTril(a, lu, -1_I4B)
  CALL OK(ALL(lu(3, :) .EQ. [31, 32, 0]), "GetTril(a, lu, -1)")
  CALL OK(ALL(lu(1, :) .EQ. 0), "GetTril(a, lu, -1): row 1")
END BLOCK

! Test 3: the vector version takes (A, flate, lu, diagNo)
BLOCK
  INTEGER(I4B), ALLOCATABLE :: v(:)
  CALL GetTriu(a, .TRUE., v, 1_I4B)
  CALL OK(ALL(v .EQ. [12, 23, 13]), "GetTriu(a, flate, v, 1)")
  CALL GetTril(a, .TRUE., v, -1_I4B)
  CALL OK(ALL(v .EQ. [21, 32, 31]), "GetTril(a, flate, v, -1)")
END BLOCK

END PROGRAM main
