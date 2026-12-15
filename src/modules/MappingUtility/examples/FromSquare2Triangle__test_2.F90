!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: FromSquare2Triangle_ with names it does not support

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE MappingUtility, ONLY: FromSquare2Triangle_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: xin(2, 2) = 0.5_DFP
REAL(DFP), PARAMETER :: guard = -100.0_DFP

! Test 1: the square must be biunit
BLOCK
  REAL(DFP) :: ans(2, 2)
  INTEGER(I4B) :: nrow, ncol

  ans = guard
  nrow = -1
  ncol = -1
  CALL FromSquare2Triangle_(xin=xin, ans=ans, from="U", to="U", &
                            nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 0 .AND. ncol .EQ. 0, "wrong from: nrow and ncol")
  CALL OK(ALL(ans .EQ. guard), "wrong from: ans is not changed")
END BLOCK

! Test 2: the triangle must be unit or biunit
BLOCK
  REAL(DFP) :: ans(2, 2)
  INTEGER(I4B) :: nrow, ncol

  ans = guard
  nrow = -1
  ncol = -1
  CALL FromSquare2Triangle_(xin=xin, ans=ans, from="B", to="X", &
                            nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 0 .AND. ncol .EQ. 0, "wrong to: nrow and ncol")
  CALL OK(ALL(ans .EQ. guard), "wrong to: ans is not changed")
END BLOCK
END PROGRAM main
