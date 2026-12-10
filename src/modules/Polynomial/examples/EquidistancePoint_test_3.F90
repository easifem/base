!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: EquidistancePoint returns an empty array for prisms and
! pyramids, which are not supported yet

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Prism
USE GlobalData, ONLY: Pyramid
USE LagrangePolynomialUtility, ONLY: EquidistancePoint
USE LagrangePolynomialUtility, ONLY: EquidistancePoint_
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: the function returns a 0 by 0 array for a prism
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :)
  x = EquidistancePoint(order=1_I4B, elemType=Prism)
  CALL OK(ALL(SHAPE(x) .EQ. [0, 0]), "Prism: shape is (0, 0)")
END BLOCK

! Test 2: the function returns a 0 by 0 array for a pyramid
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :)
  x = EquidistancePoint(order=1_I4B, elemType=Pyramid)
  CALL OK(ALL(SHAPE(x) .EQ. [0, 0]), "Pyramid: shape is (0, 0)")
END BLOCK

! Test 3: the subroutine sets nrow and ncol to 0 and leaves ans alone
BLOCK
  REAL(DFP) :: x(3, 6)
  INTEGER(I4B) :: nrow, ncol
  x = 7.0_DFP
  CALL EquidistancePoint_(order=1_I4B, elemType=Prism, ans=x, &
                          nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 0_I4B .AND. ncol .EQ. 0_I4B, "Prism: nrow=ncol=0")
  CALL OK(ALL(x .EQ. 7.0_DFP), "Prism: ans unchanged")
END BLOCK

END PROGRAM main
