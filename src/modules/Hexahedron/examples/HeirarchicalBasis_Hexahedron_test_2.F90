!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Testing HeirarchicalBasis_Hexahedron with edge and facet
! orientation

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE ReferenceQuadrangle_Method, ONLY: FaceShapeMetaData_Quadrangle
USE HexahedronInterpolationUtility, ONLY: HeirarchicalBasis_Hexahedron
USE HexahedronInterpolationUtility, ONLY: EdgeConnectivity_Hexahedron
USE HexahedronInterpolationUtility, ONLY: FacetConnectivity_Hexahedron
IMPLICIT NONE

! The physical cube [-1,1]^3 has global vertex numbers g at its corners.
! An element can number it in 48 ways (axis permutations and signs).
! With the edge signs and facet codes that the mesh computes, the modes
! of the edge with global vertices g(1), g(2) and of the facet x = 1
! must be the same function of the physical point for every numbering.
! Order 4 everywhere: 3 modes per edge, 9 per facet.
INTEGER(I4B), PARAMETER :: p = 4, me = p - 1, mf = (p - 1)**2, np = 3
INTEGER(I4B), PARAMETER :: nb = 8 + 12 * me + 6 * mf + me**3
INTEGER(I4B), PARAMETER :: g(8) = [11, 4, 15, 8, 2, 13, 6, 9]
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: corner(3, 8) = RESHAPE([ &
                        -1, -1, -1, 1, -1, -1, 1, 1, -1, -1, 1, -1, &
                        -1, -1, 1, 1, -1, 1, 1, 1, 1, -1, 1, 1], [3, 8])
INTEGER(I4B), PARAMETER :: axes(3, 6) = RESHAPE([1, 2, 3, 1, 3, 2, &
                           2, 1, 3, 2, 3, 1, 3, 1, 2, 3, 2, 1], [3, 6])
REAL(DFP) :: xe(3, np), xf(3, np), refE(np, me), refF(np, mf)
REAL(DFP) :: errE, errF, errE0, errF0
INTEGER(I4B) :: ia, is, sgn(3)
LOGICAL :: first

! points on the physical edge from corner 1 to corner 2 (y = z = -1)
xe(:, 1) = [-0.4_DFP, -1.0_DFP, -1.0_DFP]
xe(:, 2) = [0.3_DFP, -1.0_DFP, -1.0_DFP]
xe(:, 3) = [0.8_DFP, -1.0_DFP, -1.0_DFP]

! points on the physical facet x = 1
xf(:, 1) = [1.0_DFP, 0.2_DFP, -0.3_DFP]
xf(:, 2) = [1.0_DFP, -0.6_DFP, 0.45_DFP]
xf(:, 3) = [1.0_DFP, 0.7_DFP, 0.8_DFP]

first = .TRUE.
errE = 0.0_DFP
errF = 0.0_DFP
errE0 = 0.0_DFP
errF0 = 0.0_DFP

DO ia = 1, 6
  DO is = 0, 7
    sgn = [1, 1, 1]
    IF (BTEST(is, 0)) sgn(1) = -1
    IF (BTEST(is, 1)) sgn(2) = -1
    IF (BTEST(is, 2)) sgn(3) = -1
    CALL Compare(axes(:, ia), sgn)
  END DO
END DO

! Test 1 and 2: with orientation the shared modes agree
CALL OK(errE .LT. tol, "edge modes agree for all 48 numberings")
CALL OK(errF .LT. tol, "facet modes agree for all 48 numberings")

! Test 3 and 4: without orientation they do not
CALL OK(errE0 .GT. 1.0E-3_DFP, "without edgeOrient the edge modes differ")
CALL OK(errF0 .GT. 1.0E-3_DFP, "without faceOrient the facet modes differ")

CONTAINS

SUBROUTINE Compare(ax, sg)
  INTEGER(I4B), INTENT(IN) :: ax(3), sg(3)
  !! local coordinate i is sg(i) times physical coordinate ax(i)

  REAL(DFP) :: rot(3, 3), xl(3), le(3, np), lf(3, np)
  REAL(DFP) :: ve(np, nb), vf(np, nb), we(np, nb), wf(np, nb)
  INTEGER(I4B) :: pm(8), edges(2, 12), fcon(4, 6), eo(12), fo(3, 6)
  INTEGER(I4B) :: face(4), sorted(4), ii, jj, eid, fid, a

  ! local point = rot * physical point
  rot = 0.0_DFP
  DO ii = 1, 3
    rot(ii, ax(ii)) = REAL(sg(ii), DFP)
  END DO

  ! pm(i) is the physical corner of local corner i
  DO ii = 1, 8
    xl = MATMUL(TRANSPOSE(rot), corner(:, ii))
    DO jj = 1, 8
      IF (ALL(ABS(corner(:, jj) - xl) .LT. 0.5_DFP)) pm(ii) = jj
    END DO
  END DO

  edges = EdgeConnectivity_Hexahedron("Hierarchy", "H1")
  fcon = FacetConnectivity_Hexahedron("Hierarchy", "H1")

  DO ii = 1, 12
    eo(ii) = MERGE(-1_I4B, 1_I4B, g(pm(edges(1, ii))) .GT. &
                   g(pm(edges(2, ii))))
    IF (ANY(pm(edges(:, ii)) .EQ. 1) .AND. ANY(pm(edges(:, ii)) .EQ. 2)) &
      eid = ii
  END DO

  DO ii = 1, 6
    face = g(pm(fcon(:, ii)))
    CALL FaceShapeMetaData_Quadrangle(face=face, sorted_face=sorted, &
                                      faceOrient=fo(:, ii))
    ! physical facet x = 1 has corners 2, 3, 6 and 7
    IF (ALL(corner(1, pm(fcon(:, ii))) .GT. 0.0_DFP)) fid = ii
  END DO

  le = MATMUL(rot, xe)
  lf = MATMUL(rot, xf)

  ve = HeirarchicalBasis_Hexahedron(pb1=p, pb2=p, pb3=p, pxy1=p, pxy2=p, &
         pxz1=p, pxz2=p, pyz1=p, pyz2=p, px1=p, px2=p, px3=p, px4=p, &
         py1=p, py2=p, py3=p, py4=p, pz1=p, pz2=p, pz3=p, pz4=p, xij=le, &
         edgeOrient=eo, faceOrient=fo)
  vf = HeirarchicalBasis_Hexahedron(pb1=p, pb2=p, pb3=p, pxy1=p, pxy2=p, &
         pxz1=p, pxz2=p, pyz1=p, pyz2=p, px1=p, px2=p, px3=p, px4=p, &
         py1=p, py2=p, py3=p, py4=p, pz1=p, pz2=p, pz3=p, pz4=p, xij=lf, &
         edgeOrient=eo, faceOrient=fo)
  we = HeirarchicalBasis_Hexahedron(p=p, q=p, r=p, xij=le)
  wf = HeirarchicalBasis_Hexahedron(p=p, q=p, r=p, xij=lf)

  a = 8 + (eid - 1) * me
  jj = 8 + 12 * me + (fid - 1) * mf

  IF (first) THEN
    refE = ve(:, a + 1:a + me)
    refF = vf(:, jj + 1:jj + mf)
    first = .FALSE.
  END IF

  errE = MAX(errE, MAXVAL(ABS(ve(:, a + 1:a + me) - refE)))
  errF = MAX(errF, MAXVAL(ABS(vf(:, jj + 1:jj + mf) - refF)))
  errE0 = MAX(errE0, MAXVAL(ABS(we(:, a + 1:a + me) - refE)))
  errF0 = MAX(errF0, MAXVAL(ABS(wf(:, jj + 1:jj + mf) - refF)))
END SUBROUTINE Compare

END PROGRAM main
