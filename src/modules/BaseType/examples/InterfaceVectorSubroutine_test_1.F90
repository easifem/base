!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing InterfaceVectorSubroutine
!
! A subroutine that returns a vector is called through a procedure
! pointer. It writes to the first entries of a larger vector.

PROGRAM main
USE BaseType, ONLY: InterfaceVectorSubroutine
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
PROCEDURE(InterfaceVectorSubroutine), POINTER :: f

f => TwiceArgs

! Test 1: tsize is the number of entries written
BLOCK
  REAL(DFP) :: ans(5)
  INTEGER(I4B) :: tsize
  ans = -1.0_DFP
  CALL f(args=[1.0_DFP, 2.0_DFP, 3.0_DFP], nargs=3_I4B, ans=ans, &
         tsize=tsize)
  CALL OK(tsize .EQ. 3, "tsize")
  CALL OK(ALL(ABS(ans(1:3) - [2.0_DFP, 4.0_DFP, 6.0_DFP]) .LT. tol), &
          "values")
  CALL OK(ALL(ABS(ans(4:5) + 1.0_DFP) .LT. tol), &
          "entries beyond tsize do not change")
END BLOCK

CONTAINS

!> Returns two times the first nargs entries of args
SUBROUTINE TwiceArgs(args, nargs, ans, tsize)
  REAL(DFP), INTENT(IN) :: args(:)
  !! arguments of the function
  INTEGER(I4B), INTENT(IN) :: nargs
  !! number of arguments in args
  REAL(DFP), INTENT(INOUT) :: ans(:)
  !! value of the function in ans(1:tsize)
  INTEGER(I4B), INTENT(OUT) :: tsize
  !! number of entries written to ans
  tsize = nargs
  ans(1:tsize) = 2.0_DFP * args(1:nargs)
END SUBROUTINE TwiceArgs

END PROGRAM main
