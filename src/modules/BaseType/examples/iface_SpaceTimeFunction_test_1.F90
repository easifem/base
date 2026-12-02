!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing iface_SpaceTimeFunction
!
! A function of space and time is called through a procedure pointer.

PROGRAM main
USE BaseType, ONLY: iface_SpaceTimeFunction
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
PROCEDURE(iface_SpaceTimeFunction), POINTER :: f

f => SumTimesTime

! Test 1: the pointer calls the function in 1D, 2D and 3D
BLOCK
  CALL OK(ABS(f(x=[2.0_DFP], t=3.0_DFP) - 6.0_DFP) .LT. tol, "1D")
  CALL OK(ABS(f(x=[1.0_DFP, 2.0_DFP], t=3.0_DFP) - 9.0_DFP) .LT. tol, &
          "2D")
  CALL OK(ABS(f(x=[1.0_DFP, 2.0_DFP, 3.0_DFP], t=0.5_DFP) &
              - 3.0_DFP) .LT. tol, "3D")
END BLOCK

! Test 2: the function is passed to a procedure as an argument
BLOCK
  CALL OK(ABS(Jump(SumTimesTime, 1.0_DFP, 4.0_DFP) - 9.0_DFP) .LT. tol, &
          "as an argument")
END BLOCK

CONTAINS

!> Returns the sum of x times t
PURE FUNCTION SumTimesTime(x, t) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x(:)
  !! point in space
  REAL(DFP), INTENT(IN) :: t
  !! time
  REAL(DFP) :: ans
  !! SUM(x) * t
  ans = SUM(x) * t
END FUNCTION SumTimesTime

!> Returns the change of func at [1, 2] from time t1 to time t2
FUNCTION Jump(func, t1, t2) RESULT(ans)
  PROCEDURE(iface_SpaceTimeFunction) :: func
  !! function of space and time
  REAL(DFP), INTENT(IN) :: t1
  !! start time
  REAL(DFP), INTENT(IN) :: t2
  !! end time
  REAL(DFP) :: ans
  !! func at t2 minus func at t1
  REAL(DFP) :: x(2)
  x = [1.0_DFP, 2.0_DFP]
  ans = func(x=x, t=t2) - func(x=x, t=t1)
END FUNCTION Jump

END PROGRAM main
