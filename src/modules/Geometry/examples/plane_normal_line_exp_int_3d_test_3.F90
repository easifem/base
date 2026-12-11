!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Constant and expression as normal of plane_normal_line_exp_int_3d
!
! Description:
!   plane_normal_line_exp_int_3d does not change the normal of the
!   plane. The normal can be a constant or an expression, and it can
!   have any length.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Plane_Method, ONLY: plane_normal_line_exp_int_3d
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: normal(3) = [0.0_DFP, 0.0_DFP, 2.0_DFP]
REAL(DFP), PARAMETER :: pp(3) = [0.0_DFP, 0.0_DFP, 1.0_DFP]
REAL(DFP), PARAMETER :: p1(3) = [1.0_DFP, 2.0_DFP, -1.0_DFP]
REAL(DFP), PARAMETER :: p2(3) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
REAL(DFP), PARAMETER :: expected(3) = [1.0_DFP, 2.0_DFP, 1.0_DFP]
REAL(DFP) :: pint(3)
INTEGER(I4B) :: ival

! Test 1: the normal is a constant
CALL plane_normal_line_exp_int_3d(pp, normal, p1, p2, ival, pint)
CALL OK(ival .EQ. 1_I4B, "constant: ival = 1")
CALL OK(ALL(ABS(pint - expected) .LT. tol), "constant: pint = (1, 2, 1)")

! Test 2: the normal is an expression
CALL plane_normal_line_exp_int_3d(pp, -3.0_DFP * normal, p1, p2, ival, pint)
CALL OK(ival .EQ. 1_I4B, "expression: ival = 1")
CALL OK(ALL(ABS(pint - expected) .LT. tol), "expression: pint = (1, 2, 1)")

END PROGRAM main
