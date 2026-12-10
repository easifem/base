!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing LagrangeGradientEvalAll_Tetrahedron_ for order 3

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TetrahedronInterpolationUtility, ONLY: EquidistancePoint_Tetrahedron
USE TetrahedronInterpolationUtility, ONLY: &
  LagrangeGradientEvalAll_Tetrahedron_
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: order = 3, n = 20, np = 2
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), ALLOCATABLE :: nodes(:, :)
REAL(DFP) :: p(3, np), dN(np, n, 3)
INTEGER(I4B) :: dim1, dim2, dim3, ii

nodes = EquidistancePoint_Tetrahedron(order=order)
p(:, 1) = [0.1_DFP, 0.2_DFP, 0.4_DFP]
p(:, 2) = [0.25_DFP, 0.05_DFP, 0.3_DFP]

CALL LagrangeGradientEvalAll_Tetrahedron_(order=order, x=p, xij=nodes, &
                                          ans=dN, dim1=dim1, dim2=dim2, &
                                          dim3=dim3)

! Test 1: sizes
CALL OK(dim1 .EQ. np .AND. dim2 .EQ. n .AND. dim3 .EQ. 3, "sizes")

! Test 2: gradient of f = z**3 is (0, 0, 3 z**2)
BLOCK
  REAL(DFP) :: f(n), g(3)
  LOGICAL :: isok
  f = nodes(3, :)**3
  isok = .TRUE.
  DO ii = 1, np
    g = MATMUL(f, dN(ii, :, :))
    isok = isok .AND. ALL(ABS(g - [0.0_DFP, 0.0_DFP, &
                                   3.0_DFP * p(3, ii)**2]) .LT. tol)
  END DO
  CALL OK(isok, "gradient of z**3")
END BLOCK

! Test 3: gradient of f = x z**2 is (z**2, 0, 2 x z)
BLOCK
  REAL(DFP) :: f(n), g(3)
  LOGICAL :: isok
  f = nodes(1, :) * nodes(3, :)**2
  isok = .TRUE.
  DO ii = 1, np
    g = MATMUL(f, dN(ii, :, :))
    isok = isok .AND. ALL(ABS(g - [p(3, ii)**2, 0.0_DFP, &
                                   2.0_DFP * p(1, ii) * p(3, ii)]) .LT. tol)
  END DO
  CALL OK(isok, "gradient of x z**2")
END BLOCK

END PROGRAM main
