!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Testing BarycentricEdgeBasis_Tetrahedron with edge orientation

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TetrahedronInterpolationUtility, ONLY: BarycentricEdgeBasis_Tetrahedron
USE TetrahedronInterpolationUtility, ONLY: EdgeConnectivity_Tetrahedron
IMPLICIT NONE

! The edge with global vertices 1 and 2 is seen by all 24 local
! numberings of a tetrahedron with global vertices 1, 2, 3 and 4.
! The mesh sets the edge orientation to -1 when the global number of the
! first vertex is larger than the second. With this orientation the edge
! modes on this edge must be the same for every numbering.
! Order 5 gives 4 modes per edge, with kernels of degree 0 to 3.
INTEGER(I4B), PARAMETER :: p = 5, m = p - 1, np = 3
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: mu(4, np), ref(np, m), err, errNoOrient
INTEGER(I4B) :: perm(4), i, j, k, l
LOGICAL :: first

! points on the edge in global barycentric coordinates
mu(:, 1) = [0.2_DFP, 0.8_DFP, 0.0_DFP, 0.0_DFP]
mu(:, 2) = [0.65_DFP, 0.35_DFP, 0.0_DFP, 0.0_DFP]
mu(:, 3) = [0.9_DFP, 0.1_DFP, 0.0_DFP, 0.0_DFP]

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
CALL OK(err .LT. tol, "edge modes agree for all 24 numberings")

! Test 2: without orientation they do not, which is the bug of #1175
CALL OK(errNoOrient .GT. 1.0E-3_DFP, "without orientation they differ")

CONTAINS

SUBROUTINE Compare(g)
  INTEGER(I4B), INTENT(IN) :: g(4)
  !! g(i) is the global number of local vertex i

  REAL(DFP) :: lambda(4, np), v(np, 6 * m), w(np, 6 * m)
  INTEGER(I4B) :: conn(2, 6), eo(6), e, eid, a

  conn = EdgeConnectivity_Tetrahedron("Hierarchy", "H1")

  DO e = 1, 6
    eo(e) = MERGE(-1_I4B, 1_I4B, g(conn(1, e)) .GT. g(conn(2, e)))
    ! the shared edge has global vertices 1 and 2
    IF (g(conn(1, e)) + g(conn(2, e)) .EQ. 3 .AND. &
        MAX(g(conn(1, e)), g(conn(2, e))) .EQ. 2) eid = e
  END DO

  DO a = 1, 4
    lambda(a, :) = mu(g(a), :)
  END DO

  v = BarycentricEdgeBasis_Tetrahedron(pe1=p, pe2=p, pe3=p, pe4=p, &
                                       pe5=p, pe6=p, lambda=lambda, &
                                       edgeOrient=eo)
  w = BarycentricEdgeBasis_Tetrahedron(pe1=p, pe2=p, pe3=p, pe4=p, &
                                       pe5=p, pe6=p, lambda=lambda)

  a = (eid - 1) * m
  IF (first) THEN
    ref = v(:, a + 1:a + m)
    first = .FALSE.
  END IF

  err = MAX(err, MAXVAL(ABS(v(:, a + 1:a + m) - ref)))
  errNoOrient = MAX(errNoOrient, MAXVAL(ABS(w(:, a + 1:a + m) - ref)))
END SUBROUTINE Compare

END PROGRAM main
