!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: EquidistanceInPoint_Prism returns an array with no points

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE PrismInterpolationUtility, ONLY: EquidistanceInPoint_Prism
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), ALLOCATABLE :: x(:, :)
LOGICAL :: isok

x = EquidistanceInPoint_Prism(order=2_I4B)
isok = ALLOCATED(x)
IF (isok) isok = ALL(SHAPE(x) .EQ. [3, 0])
CALL OK(isok, "shape is (3, 0)")

END PROGRAM main
