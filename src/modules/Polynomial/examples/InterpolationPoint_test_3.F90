!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: InterpolationPoint returns an empty array for prisms and
! pyramids, which are not supported yet

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Equidistance
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Prism
USE GlobalData, ONLY: Pyramid
USE LagrangePolynomialUtility, ONLY: InterpolationPoint
USE LagrangePolynomialUtility, ONLY: InterpolationPoint_
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: the function returns a 0 by 0 array for a prism
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :)
  x = InterpolationPoint(order=1_I4B, elemType=Prism, &
                         ipType=Equidistance, layout="VEFC")
  CALL OK(ALL(SHAPE(x) .EQ. [0, 0]), "Prism: shape is (0, 0)")
END BLOCK

! Test 2: the function returns a 0 by 0 array for a pyramid
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :)
  x = InterpolationPoint(order=1_I4B, elemType=Pyramid, &
                         ipType=Equidistance, layout="VEFC")
  CALL OK(ALL(SHAPE(x) .EQ. [0, 0]), "Pyramid: shape is (0, 0)")
END BLOCK

! Test 3: the subroutine sets nrow and ncol to 0 and leaves ans alone
BLOCK
  REAL(DFP) :: x(3, 5)
  INTEGER(I4B) :: nrow, ncol
  x = 7.0_DFP
  CALL InterpolationPoint_(order=1_I4B, elemType=Pyramid, &
                           ipType=Equidistance, layout="VEFC", &
                           ans=x, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 0_I4B .AND. ncol .EQ. 0_I4B, "Pyramid: nrow=ncol=0")
  CALL OK(ALL(x .EQ. 7.0_DFP), "Pyramid: ans unchanged")
END BLOCK

END PROGRAM main
