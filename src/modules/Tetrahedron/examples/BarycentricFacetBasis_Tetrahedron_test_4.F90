!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Testing BarycentricFacetBasis_Tetrahedron with facet orientation

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE ReferenceTriangle_Method, ONLY: FaceShapeMetaData_Triangle
USE TetrahedronInterpolationUtility, ONLY: BarycentricFacetBasis_Tetrahedron
USE TetrahedronInterpolationUtility, ONLY: FacetConnectivity_Tetrahedron
IMPLICIT NONE

! The facet with global vertices 1, 2 and 3 is seen by all 24 local
! numberings of a tetrahedron with global vertices 1, 2, 3 and 4.
! With the orientation set by FaceShapeMetaData_Triangle, the facet
! modes on this facet must be the same for every numbering.
! Order 5 gives 6 modes per facet, with kernels of degree 0 to 2.
INTEGER(I4B), PARAMETER :: p = 5, m = (p - 1) * (p - 2) / 2, np = 3
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: mu(4, np), ref(np, m), err, errNoOrient
INTEGER(I4B) :: perm(4), i, j, k, l
LOGICAL :: first

! points on the facet in global barycentric coordinates, mu(4, :) = 0
mu(:, 1) = [0.2_DFP, 0.3_DFP, 0.5_DFP, 0.0_DFP]
mu(:, 2) = [0.6_DFP, 0.1_DFP, 0.3_DFP, 0.0_DFP]
mu(:, 3) = [0.15_DFP, 0.55_DFP, 0.3_DFP, 0.0_DFP]

first = .TRUE.
err = 0.0_DFP
errNoOrient = 0.0_DFP

DO i = 1, 4
  DO j = 1, 4
    DO k = 1, 4
      DO l = 1, 4
        IF (i == j .OR. i == k .OR. i == l .OR. j == k .OR. j == l &
            .OR. k == l) CYCLE
        perm = [i, j, k, l]
        CALL Compare(perm)
      END DO
    END DO
  END DO
END DO

! Test 1: with orientation the modes agree for all numberings
CALL OK(err .LT. tol, "facet modes agree for all 24 numberings")

! Test 2: without orientation they do not, which is the bug of #1175
CALL OK(errNoOrient .GT. 1.0E-3_DFP, "without orientation they differ")

CONTAINS

SUBROUTINE Compare(g)
  INTEGER(I4B), INTENT(IN) :: g(4)
  !! g(i) is the global number of local vertex i

  REAL(DFP) :: lambda(4, np), v(np, 4 * m), w(np, 4 * m)
  INTEGER(I4B) :: conn(3, 4), fo(2, 4), face0(3), sorted(3), f, fid, a

  conn = FacetConnectivity_Tetrahedron("Hierarchy", "H1")

  DO f = 1, 4
    face0 = g(conn(:, f))
    CALL FaceShapeMetaData_Triangle(face=face0, sorted_face=sorted, &
                                    faceOrient=fo(:, f))
    ! the shared facet does not contain global vertex 4
    IF (ALL(face0 .NE. 4)) fid = f
  END DO

  DO a = 1, 4
    lambda(a, :) = mu(g(a), :)
  END DO

  v = BarycentricFacetBasis_Tetrahedron(ps1=p, ps2=p, ps3=p, ps4=p, &
                                        lambda=lambda, faceOrient=fo)
  w = BarycentricFacetBasis_Tetrahedron(ps1=p, ps2=p, ps3=p, ps4=p, &
                                        lambda=lambda)

  a = (fid - 1) * m
  IF (first) THEN
    ref = v(:, a + 1:a + m)
    first = .FALSE.
  END IF

  err = MAX(err, MAXVAL(ABS(v(:, a + 1:a + m) - ref)))
  errNoOrient = MAX(errNoOrient, MAXVAL(ABS(w(:, a + 1:a + m) - ref)))
END SUBROUTINE Compare

END PROGRAM main
