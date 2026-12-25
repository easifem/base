!> author: Vikas Sharma, Ph.D.
! date: 2026-12-25
! summary: Contains_Point_Prism for points inside, outside and on the
! boundary
!
! Description:
!   Uses the unit prism and a distorted prism. The points come from
!   reference coordinates, so the expected result is known. The special
!   cases are zero volume, reversed orientation and extra nodes.

PROGRAM main
USE BaseType, ONLY: ReferencePrism_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE ReferencePrism_Method, ONLY: Contains_Point_Prism
USE ReferencePrism_Method, ONLY: RefCoord_Prism
USE ReferencePrism_Method, ONLY: ReferencePrism
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: inside(3) = [0.4_DFP, 0.4_DFP, 0.3_DFP]
REAL(DFP), PARAMETER :: outside(3) = [0.7_DFP, 0.7_DFP, 0.5_DFP]
!! in the bounding box, the other half of the cube

TYPE(ReferencePrism_) :: ref
REAL(DFP) :: unit(3, 6), warped(3, 6)

ref = ReferencePrism(nsd=3_I4B)
unit = RefCoord_Prism("UNIT")
warped(:, 1) = [0.1_DFP, -0.2_DFP, 0.0_DFP]
warped(:, 2) = [2.2_DFP, 0.1_DFP, 0.3_DFP]
warped(:, 3) = [-0.2_DFP, 1.9_DFP, -0.2_DFP]
warped(:, 4) = [0.2_DFP, 0.1_DFP, 1.7_DFP]
warped(:, 5) = [1.8_DFP, -0.3_DFP, 2.2_DFP]
warped(:, 6) = [0.1_DFP, 2.2_DFP, 2.3_DFP]

! Test 1: simple points in the unit prism
CALL OK(Contains_Point_Prism(ref, unit, inside), "unit: inside")
CALL OK(.NOT. Contains_Point_Prism(ref, unit, outside), "unit: outside")

! Test 2: a grid of reference coordinates
CALL CheckAll(unit, "unit")
CALL CheckAll(warped, "warped")

! Test 3: a prism of zero volume contains no point
BLOCK
  REAL(DFP) :: flat(3, 6)

  ! all vertices are in an inclined plane
  flat = unit
  flat(3, :) = 0.1_DFP + 0.3_DFP * unit(1, :) + 0.7_DFP * unit(2, :)
  CALL OK(.NOT. Contains_Point_Prism(ref, flat, &
                                     SUM(flat, dim=2) / 6.0_DFP), &
          "zero volume")
END BLOCK

! Test 4: reversed orientation
BLOCK
  INTEGER(I4B), PARAMETER :: order(6) = [4, 5, 6, 1, 2, 3]
  CALL OK(Contains_Point_Prism(ref, unit(:, order), inside), &
          "reversed: inside")
  CALL OK(.NOT. Contains_Point_Prism(ref, unit(:, order), outside), &
          "reversed: outside")
END BLOCK

! Test 5: only the first six columns matter
BLOCK
  REAL(DFP) :: high(3, 18)
  high = 100.0_DFP
  high(:, 1:6) = unit
  CALL OK(Contains_Point_Prism(ref, high, inside), "more nodes: inside")
  CALL OK(.NOT. Contains_Point_Prism(ref, high, outside), &
          "more nodes: outside")
END BLOCK

CONTAINS

! Checks a grid of points in the prism, and points just outside it.
! The grid has points inside and on all faces, edges and vertices.
SUBROUTINE CheckAll(xij, msg)
  REAL(DFP), INTENT(IN) :: xij(3, 6)
  !! vertex coordinates
  CHARACTER(*), INTENT(IN) :: msg
  !! name of the prism
  REAL(DFP), PARAMETER :: grid(4) = [0.0_DFP, 0.25_DFP, 0.75_DFP, 1.0_DFP]
  REAL(DFP), PARAMETER :: third = 1.0_DFP / 3.0_DFP
  REAL(DFP), PARAMETER :: centre(3) = [third, third, 0.5_DFP]
  REAL(DFP), PARAMETER :: gap = 1.0E-3_DFP
  REAL(DFP) :: xi(3)
  INTEGER(I4B) :: ii, jj, kk
  LOGICAL(LGT) :: isin, onFace

  DO kk = 1, 4
    DO jj = 1, 4
      ! grid(ii) + grid(jj) <= 1, so the point is in the triangle
      DO ii = 1, 5 - jj
        xi = [grid(ii), grid(jj), grid(kk)]
        isin = Contains_Point_Prism(ref, xij, Map(xij, xi))
        CALL OK(isin, msg//": in the prism")

        onFace = ANY(xi .LE. 0.0_DFP) .OR. xi(3) .GE. 1.0_DFP &
                 .OR. xi(1) + xi(2) .GE. 1.0_DFP
        IF (onFace) THEN
          ! move the point away from the centre
          xi = xi + gap * (xi - centre)
          isin = Contains_Point_Prism(ref, xij, Map(xij, xi))
          CALL OK(.NOT. isin, msg//": just outside")
        END IF
      END DO
    END DO
  END DO
END SUBROUTINE CheckAll

! The point of the prism with the reference coordinates xi
PURE FUNCTION Map(xij, xi) RESULT(ans)
  REAL(DFP), INTENT(IN) :: xij(3, 6)
  !! vertex coordinates
  REAL(DFP), INTENT(IN) :: xi(3)
  !! reference coordinates, from 0 to 1
  REAL(DFP) :: ans(3)
  REAL(DFP) :: tri(3)

  ! first triangle, then the direction from bottom to top
  tri = [1.0_DFP - xi(1) - xi(2), xi(1), xi(2)]
  ans = (1.0_DFP - xi(3)) * MATMUL(xij(:, 1:3), tri) &
        + xi(3) * MATMUL(xij(:, 4:6), tri)
END FUNCTION Map

END PROGRAM main
