!> author: Vikas Sharma, Ph.D.
! date: 2026-12-25
! summary: Testing Area3D_Quadrangle for planar rectangles

PROGRAM main
USE GlobalData, ONLY: DFP
USE ReferenceQuadrangle_Method, ONLY: Area3D_Quadrangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
REAL(DFP) :: q(3, 4), area

! Test 1: rectangle in the xy plane
q = RESHAPE([0.0_DFP, 0.0_DFP, 0.0_DFP, 2.0_DFP, 0.0_DFP, 0.0_DFP, &
             2.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP], &
            [3, 4])
CALL Area3D_Quadrangle(q, area)
CALL OK(ABS(area - 2.0_DFP) .LT. tol, "rectangle in the xy plane")

! Test 2: rectangle in an inclined plane, with sides 2 and 5
q = RESHAPE([0.0_DFP, 0.0_DFP, 0.0_DFP, 2.0_DFP, 0.0_DFP, 0.0_DFP, &
             2.0_DFP, 3.0_DFP, 4.0_DFP, 0.0_DFP, 3.0_DFP, 4.0_DFP], &
            [3, 4])
CALL Area3D_Quadrangle(q, area)
CALL OK(ABS(area - 10.0_DFP) .LT. tol, "rectangle in an inclined plane")
END PROGRAM main
