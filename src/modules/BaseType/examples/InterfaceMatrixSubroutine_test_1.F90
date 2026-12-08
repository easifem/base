!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing InterfaceMatrixSubroutine
!
! A subroutine that returns a matrix is called through a procedure
! pointer. It writes to the leading block of a larger matrix.

PROGRAM main
USE BaseType, ONLY: InterfaceMatrixSubroutine
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
PROCEDURE(InterfaceMatrixSubroutine), POINTER :: f

f => ArgsInRows

! Test 1: nrow and ncol give the size of the block that is written
BLOCK
  REAL(DFP) :: ans(4, 4)
  INTEGER(I4B) :: nrow, ncol
  ans = -1.0_DFP
  CALL f(args=[1.0_DFP, 2.0_DFP, 3.0_DFP], nargs=3_I4B, ans=ans, &
         nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 2, "nrow")
  CALL OK(ncol .EQ. 3, "ncol")
  CALL OK(ALL(ABS(ans(1, 1:3) - [1.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
          "row 1")
  CALL OK(ALL(ABS(ans(2, 1:3) - [2.0_DFP, 4.0_DFP, 6.0_DFP]) .LT. tol), &
          "row 2")
  CALL OK(ALL(ABS(ans(3:4, :) + 1.0_DFP) .LT. tol), &
          "rows beyond nrow do not change")
  CALL OK(ALL(ABS(ans(:, 4) + 1.0_DFP) .LT. tol), &
          "columns beyond ncol do not change")
END BLOCK

CONTAINS

!> Returns args in row 1 and two times args in row 2
SUBROUTINE ArgsInRows(args, nargs, ans, nrow, ncol)
  REAL(DFP), INTENT(IN) :: args(:)
  !! arguments of the function
  INTEGER(I4B), INTENT(IN) :: nargs
  !! number of arguments in args
  REAL(DFP), INTENT(INOUT) :: ans(:, :)
  !! value of the function in ans(1:nrow, 1:ncol)
  INTEGER(I4B), INTENT(OUT) :: nrow, ncol
  !! number of rows and columns written to ans
  nrow = 2
  ncol = nargs
  ans(1, 1:ncol) = args(1:nargs)
  ans(2, 1:ncol) = 2.0_DFP * args(1:nargs)
END SUBROUTINE ArgsInRows

END PROGRAM main
