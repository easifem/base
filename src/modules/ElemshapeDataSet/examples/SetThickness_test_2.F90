!> author: Vikas Sharma, Ph. D.
! date: 2026-12-27
! summary: SetThickness when the arrays are larger than the stored data

PROGRAM main
USE BaseType, ONLY: STElemShapeData_
USE ElemShapeData_Method, ONLY: ALLOCATE
USE ElemShapeData_Method, ONLY: SetThickness
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: junk = 7.0_DFP
! shape functions of a line with 2 nodes at 3 points
REAL(DFP), PARAMETER :: N(2, 3) = RESHAPE([1.0_DFP, 0.0_DFP, 0.5_DFP, &
                                           0.5_DFP, 0.0_DFP, 1.0_DFP], &
                                          [2, 3])
! the same data in larger arrays
REAL(DFP) :: N2(4, 6), T2(3)
TYPE(STElemShapeData_) :: st

CALL ALLOCATE (st, nsd=2, xidim=1, nns=2, nips=3, nnt=2)
N2 = junk
N2(1:2, 1:3) = N
T2 = junk
T2(1:2) = 0.5_DFP

! Test 1: nodal thickness [1, 3]
BLOCK
  DEALLOCATE (st%thickness)
  ALLOCATE (st%thickness(5))
  st%thickness = junk
  CALL SetThickness(obj=st, val=[1.0_DFP, 3.0_DFP], N=N2)
  CALL OK(ALL(ABS(st%thickness(1:3) - [1.0_DFP, 2.0_DFP, 3.0_DFP]) &
              .LT. tol), "space: thickness = [1, 2, 3]")
  CALL OK(ALL(ABS(st%thickness(4:5) - junk) .LT. tol), &
          "space: spare entries do not change")
END BLOCK

! Test 2: T = [1/2, 1/2] gives the nodal thickness [2, 4]
BLOCK
  REAL(DFP) :: val(2, 2)

  val(:, 1) = [1.0_DFP, 3.0_DFP]
  val(:, 2) = [3.0_DFP, 5.0_DFP]
  CALL SetThickness(obj=st, val=val, N=N2, T=T2)
  CALL OK(ALL(ABS(st%thickness(1:3) - [2.0_DFP, 3.0_DFP, 4.0_DFP]) &
              .LT. tol), "space-time: thickness = [2, 3, 4]")
END BLOCK

END PROGRAM main
