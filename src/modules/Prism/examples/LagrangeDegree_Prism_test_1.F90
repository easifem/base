!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing the monomial exponents of LagrangeDegree_Prism

PROGRAM main
USE GlobalData, ONLY: I4B
USE PrismInterpolationUtility, ONLY: LagrangeDegree_Prism
USE PrismInterpolationUtility, ONLY: LagrangeDOF_Prism
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), ALLOCATABLE :: degree(:, :)

! Test 1: order 0 has one monomial, the constant
degree = LagrangeDegree_Prism(order=0_I4B)
CALL OK(ALL(SHAPE(degree) .EQ. [1, 3]), "order 0: shape is (1, 3)")
CALL OK(ALL(degree .EQ. 0), "order 0: constant monomial")

! Test 2: order 1 has the monomials 1, x, y, z, xz, yz
BLOCK
  INTEGER(I4B) :: expected(6, 3)
  expected(:, 1) = [0, 1, 0, 0, 1, 0]
  expected(:, 2) = [0, 0, 1, 0, 0, 1]
  expected(:, 3) = [0, 0, 0, 1, 1, 1]
  degree = LagrangeDegree_Prism(order=1_I4B)
  CALL OK(ALL(SHAPE(degree) .EQ. [6, 3]), "order 1: shape is (6, 3)")
  CALL OK(ALL(degree .EQ. expected), "order 1: exponents")
END BLOCK

! Test 3: order 3 has LagrangeDOF_Prism distinct monomials in range
BLOCK
  INTEGER(I4B), PARAMETER :: order = 3
  INTEGER(I4B), ALLOCATABLE :: code(:)
  INTEGER(I4B) :: ii
  degree = LagrangeDegree_Prism(order=order)
  CALL OK(SIZE(degree, 1) .EQ. LagrangeDOF_Prism(order=order), &
          "order 3: number of monomials")
  CALL OK(ALL(degree .GE. 0) .AND. ALL(degree(:, 3) .LE. order) .AND. &
          ALL(degree(:, 1) + degree(:, 2) .LE. order), &
          "order 3: a + b <= order and c <= order")
  code = degree(:, 1) + 10 * degree(:, 2) + 100 * degree(:, 3)
  CALL OK(ALL([(COUNT(code .EQ. code(ii)) .EQ. 1, ii=1, SIZE(code))]), &
          "order 3: monomials are distinct")
END BLOCK

END PROGRAM main
