!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing SIZE of quadrature points

PROGRAM main
USE BaseType, ONLY: QuadraturePoint_
USE GlobalData, ONLY: I4B
USE QuadraturePoint_Method, ONLY: Initiate
USE QuadraturePoint_Method, ONLY: SIZE
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(QuadraturePoint_) :: obj

CALL Initiate(obj=obj, tXi=2_I4B, tpoints=5_I4B)

! Test 1: dims 1 gives the number of rows, txi + 1
CALL OK(SIZE(obj, 1_I4B) .EQ. 3_I4B, "SIZE: dims 1 is txi + 1")

! Test 2: dims 2 gives the number of points
CALL OK(SIZE(obj, 2_I4B) .EQ. 5_I4B, "SIZE: dims 2 is number of points")

END PROGRAM main
