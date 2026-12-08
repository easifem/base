!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing InterfaceScalarSubroutine
!
! A subroutine that returns a scalar is called through a procedure
! pointer.

PROGRAM main
USE BaseType, ONLY: InterfaceScalarSubroutine
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
PROCEDURE(InterfaceScalarSubroutine), POINTER :: f

f => SumOfArgs

! Test 1: all the arguments are used
BLOCK
  REAL(DFP) :: ans
  ans = 0.0_DFP
  CALL f(args=[1.0_DFP, 2.0_DFP, 3.0_DFP], nargs=3_I4B, ans=ans)
  CALL OK(ABS(ans - 6.0_DFP) .LT. tol, "all args")
END BLOCK

! Test 2: args can be larger than nargs
BLOCK
  REAL(DFP) :: ans
  ans = 0.0_DFP
  CALL f(args=[1.0_DFP, 2.0_DFP, 100.0_DFP], nargs=2_I4B, ans=ans)
  CALL OK(ABS(ans - 3.0_DFP) .LT. tol, "first nargs args")
END BLOCK

! Test 3: a constant function needs no arguments
BLOCK
  REAL(DFP) :: ans, args(0)
  ans = 1.0_DFP
  CALL f(args=args, nargs=0_I4B, ans=ans)
  CALL OK(ABS(ans) .LT. tol, "no args")
END BLOCK

CONTAINS

!> Returns the sum of the first nargs entries of args
SUBROUTINE SumOfArgs(args, nargs, ans)
  REAL(DFP), INTENT(IN) :: args(:)
  !! arguments of the function
  INTEGER(I4B), INTENT(IN) :: nargs
  !! number of arguments in args
  REAL(DFP), INTENT(INOUT) :: ans
  !! SUM(args(1:nargs))
  ans = SUM(args(1:nargs))
END SUBROUTINE SumOfArgs

END PROGRAM main
