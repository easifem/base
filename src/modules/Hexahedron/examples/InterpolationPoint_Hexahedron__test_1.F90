!> author: Vikas Sharma, Ph.D.
! date: 2026-11-28
! summary: Testing InterpolationPoint_Hexahedron_, interpolation points
! written into an existing array

PROGRAM main
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HexahedronInterpolationUtility, ONLY: InterpolationPoint_Hexahedron
USE HexahedronInterpolationUtility, ONLY: InterpolationPoint_Hexahedron_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: same order in all directions
! The subroutine gives the points of the function
BLOCK
  REAL(DFP) :: ans(3, 30)
  REAL(DFP), ALLOCATABLE :: x(:, :)
  INTEGER(I4B) :: nrow, ncol

  ans = 0.0_DFP
  x = InterpolationPoint_Hexahedron(order=2_I4B, &
                                    ipType=ipopt%Equidistance, &
                                    layout="VEFC")
  CALL InterpolationPoint_Hexahedron_(order=2_I4B, &
                                      ipType=ipopt%Equidistance, &
                                      ans=ans, nrow=nrow, ncol=ncol, &
                                      layout="VEFC")
  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 27, "order 2: nrow=3, ncol=27")
  CALL OK(MAXVAL(ABS(ans(:, 1:27) - x)) .LT. tol, &
          "order 2: same points as the function")
END BLOCK

END PROGRAM main
