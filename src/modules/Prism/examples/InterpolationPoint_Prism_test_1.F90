!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: InterpolationPoint_Prism gives no points for unsupported types
!
! An error message goes to stderr in each test.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: GaussChebyshev
USE GlobalData, ONLY: GaussChebyshevLobatto
USE GlobalData, ONLY: GaussLegendre
USE GlobalData, ONLY: GaussLegendreLobatto
USE GlobalData, ONLY: I4B
USE PrismInterpolationUtility, ONLY: InterpolationPoint_Prism
USE PrismInterpolationUtility, ONLY: InterpolationPoint_Prism_
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: the function returns a 3 by 0 array for the Gauss types
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :)
  INTEGER(I4B) :: ipType(4), ii
  LOGICAL :: isok
  ipType = [GaussLegendre, GaussLegendreLobatto, GaussChebyshev, &
            GaussChebyshevLobatto]
  DO ii = 1, SIZE(ipType)
    x = InterpolationPoint_Prism(order=2_I4B, ipType=ipType(ii), &
                                 layout="VEFC")
    isok = ALLOCATED(x)
    IF (isok) isok = ALL(SHAPE(x) .EQ. [3, 0])
    CALL OK(isok, "Gauss type: shape is (3, 0)")
  END DO
END BLOCK

! Test 2: the subroutine sets nrow and ncol to 0
BLOCK
  REAL(DFP) :: ans(3, 6)
  INTEGER(I4B) :: nrow, ncol
  ans = -7.0_DFP
  nrow = -7
  ncol = -7
  CALL InterpolationPoint_Prism_(order=1_I4B, ipType=GaussLegendre, &
                                 ans=ans, nrow=nrow, ncol=ncol, &
                                 layout="VEFC")
  CALL OK(nrow .EQ. 0 .AND. ncol .EQ. 0, "nrow and ncol are 0")
  CALL OK(ALL(ans .EQ. -7.0_DFP), "ans is unchanged")
END BLOCK

END PROGRAM main
