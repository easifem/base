!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing iface_3DFunction
!
! A function of three real variables is called through a procedure
! pointer.

PROGRAM main
USE BaseType, ONLY: iface_3DFunction
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
PROCEDURE(iface_3DFunction), POINTER :: f

f => Weighted

! Test 1: the pointer calls the function, and the order of the arguments
! is x, y, z
BLOCK
  CALL OK(ABS(f(x=1.0_DFP, y=2.0_DFP, z=3.0_DFP) - 321.0_DFP) .LT. tol, &
          "by name")
  CALL OK(ABS(f(1.0_DFP, 2.0_DFP, 3.0_DFP) - 321.0_DFP) .LT. tol, &
          "by position")
END BLOCK

CONTAINS

!> Returns x + 10 y + 100 z
PURE FUNCTION Weighted(x, y, z) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x, y, z
  !! coordinates of the point
  REAL(DFP) :: ans
  !! x + 10 y + 100 z
  ans = x + 10.0_DFP * y + 100.0_DFP * z
END FUNCTION Weighted

END PROGRAM main
