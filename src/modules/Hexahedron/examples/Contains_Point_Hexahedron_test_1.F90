!> author: Vikas Sharma, Ph.D.
! date: 2026-12-25
! summary: Contains_Point_Hexahedron for points inside, outside and on the
! boundary
!
! Description:
!   Uses the unit cube and a distorted hexahedron with warped faces. The
!   points come from reference coordinates, so the expected result is
!   known.

PROGRAM main
USE BaseType, ONLY: ReferenceHexahedron_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE ReferenceHexahedron_Method, ONLY: Contains_Point_Hexahedron
USE ReferenceHexahedron_Method, ONLY: RefCoord_Hexahedron
USE ReferenceHexahedron_Method, ONLY: ReferenceHexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(ReferenceHexahedron_) :: ref
REAL(DFP) :: unit(3, 8), warped(3, 8)

ref = ReferenceHexahedron(nsd=3_I4B)
unit = RefCoord_Hexahedron("UNIT")
warped(:, 1) = [0.1_DFP, -0.2_DFP, 0.0_DFP]
warped(:, 2) = [2.2_DFP, 0.1_DFP, 0.3_DFP]
warped(:, 3) = [1.9_DFP, 2.3_DFP, -0.2_DFP]
warped(:, 4) = [-0.3_DFP, 1.8_DFP, 0.2_DFP]
warped(:, 5) = [0.2_DFP, 0.1_DFP, 1.7_DFP]
warped(:, 6) = [1.8_DFP, -0.3_DFP, 2.2_DFP]
warped(:, 7) = [2.3_DFP, 2.1_DFP, 1.8_DFP]
warped(:, 8) = [0.1_DFP, 2.2_DFP, 2.3_DFP]

! Test 1: simple points in the unit cube
CALL OK(Contains_Point_Hexahedron(ref, unit, &
                                  [0.2_DFP, 0.9_DFP, 0.4_DFP]), &
        "unit cube: inside")
CALL OK(.NOT. Contains_Point_Hexahedron(ref, unit, &
                                        [0.2_DFP, 1.1_DFP, 0.4_DFP]), &
        "unit cube: outside")
CALL OK(.NOT. Contains_Point_Hexahedron(ref, unit, &
                                        [0.2_DFP, 0.9_DFP, -0.01_DFP]), &
        "unit cube: just below")

! Test 2: a grid of reference coordinates
CALL CheckAll(unit, "unit cube")
CALL CheckAll(warped, "warped")

CONTAINS

! Checks a grid of points in the hexahedron, and points just outside it.
! The grid has points inside and on all faces, edges and vertices.
SUBROUTINE CheckAll(xij, msg)
  REAL(DFP), INTENT(IN) :: xij(3, 8)
  !! vertex coordinates
  CHARACTER(*), INTENT(IN) :: msg
  !! name of the hexahedron
  REAL(DFP), PARAMETER :: grid(4) = [-1.0_DFP, -0.3_DFP, 0.6_DFP, 1.0_DFP]
  REAL(DFP), PARAMETER :: gap = 1.0E-3_DFP
  REAL(DFP) :: xi(3)
  INTEGER(I4B) :: ii, jj, kk
  LOGICAL(LGT) :: isin

  DO kk = 1, 4
    DO jj = 1, 4
      DO ii = 1, 4
        xi = [grid(ii), grid(jj), grid(kk)]
        isin = Contains_Point_Hexahedron(ref, xij, Map(xij, xi))
        CALL OK(isin, msg//": in the hexahedron")

        IF (ANY(ABS(xi) .GE. 1.0_DFP)) THEN
          isin = Contains_Point_Hexahedron(ref, xij, &
                                           Map(xij, (1.0_DFP + gap) * xi))
          CALL OK(.NOT. isin, msg//": just outside")
        END IF
      END DO
    END DO
  END DO
END SUBROUTINE CheckAll

! The point of the hexahedron with the reference coordinates xi
PURE FUNCTION Map(xij, xi) RESULT(ans)
  REAL(DFP), INTENT(IN) :: xij(3, 8)
  !! vertex coordinates
  REAL(DFP), INTENT(IN) :: xi(3)
  !! coordinates in the biunit hexahedron
  REAL(DFP) :: ans(3)
  REAL(DFP) :: biunit(3, 8)
  INTEGER(I4B) :: ii

  biunit = RefCoord_Hexahedron("BIUNIT")
  ans = 0.0_DFP
  DO ii = 1, 8
    ans = ans + xij(:, ii) * PRODUCT(1.0_DFP + biunit(:, ii) * xi) / 8.0_DFP
  END DO
END FUNCTION Map

END PROGRAM main
