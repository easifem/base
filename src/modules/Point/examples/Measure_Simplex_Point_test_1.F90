!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Measure_Simplex_Point, the measure of a point is 0

PROGRAM main
USE BaseType, ONLY: ReferencePoint_
USE GlobalData, ONLY: DFP
USE ReferencePoint_Method, ONLY: Initiate
USE ReferencePoint_Method, ONLY: Measure_Simplex_Point
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP
TYPE(ReferencePoint_) :: obj
REAL(DFP) :: xij(3, 1)

! Test 1: point at the origin
BLOCK
  CALL Initiate(obj=obj, nsd=3)
  CALL OK(ABS(Measure_Simplex_Point(obj, obj%xiJ)) .LT. tol, &
          "origin: measure is 0")
END BLOCK

! Test 2: any other point
BLOCK
  xij(:, 1) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  CALL Initiate(obj=obj, nsd=3, xij=xij)
  CALL OK(ABS(Measure_Simplex_Point(refelem=obj, xij=xij)) .LT. tol, &
          "other point: measure is 0")
END BLOCK

END PROGRAM main
