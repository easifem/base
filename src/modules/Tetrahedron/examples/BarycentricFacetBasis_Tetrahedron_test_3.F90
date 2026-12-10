!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing BarycentricFacetBasis_Tetrahedron, four facet orders

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TetrahedronInterpolationUtility, ONLY: BarycentricFacetBasis_Tetrahedron
IMPLICIT NONE

! The functions of a facet of order p are the same as those of this facet
! in a basis where all the facets have order p.
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: lambda(4, 2)

lambda(:, 1) = [0.1_DFP, 0.2_DFP, 0.3_DFP, 0.4_DFP]
lambda(:, 2) = [0.4_DFP, 0.3_DFP, 0.2_DFP, 0.1_DFP]

! Test 1: facet 1 has the largest order
CALL OK(IsSame([5_I4B, 3_I4B, 4_I4B, 3_I4B]), "orders 5, 3, 4, 3")

! Test 2: facet 1 has no functions
CALL OK(IsSame([2_I4B, 3_I4B, 4_I4B, 5_I4B]), "orders 2, 3, 4, 5")

! Test 3: all the facets have the same order
CALL OK(IsSame([4_I4B, 4_I4B, 4_I4B, 4_I4B]), "orders 4, 4, 4, 4")

CONTAINS

FUNCTION IsSame(ps) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: ps(4)
  LOGICAL :: ans
  REAL(DFP), ALLOCATABLE :: mixed(:, :), same(:, :)
  INTEGER(I4B) :: fid, n, cnt

  mixed = BarycentricFacetBasis_Tetrahedron(ps1=ps(1), ps2=ps(2), &
                                            ps3=ps(3), ps4=ps(4), &
                                            lambda=lambda)

  ans = SIZE(mixed, 2) .EQ. SUM((ps - 1) * (ps - 2) / 2)

  cnt = 0
  DO fid = 1, 4
    n = (ps(fid) - 1) * (ps(fid) - 2) / 2
    same = BarycentricFacetBasis_Tetrahedron(ps1=ps(fid), ps2=ps(fid), &
                                             ps3=ps(fid), ps4=ps(fid), &
                                             lambda=lambda)
    ans = ans .AND. ALL(ABS(mixed(:, cnt + 1:cnt + n) &
                            - same(:, (fid - 1) * n + 1:fid * n)) .LT. tol)
    cnt = cnt + n
  END DO
END FUNCTION IsSame

END PROGRAM main
