!> author: Vikas Sharma, Ph.D.
! date: 2026-12-25
! summary: Contains_Point_Pyramid for points inside, outside and on the
! boundary
!
! Description:
!   Uses the unit pyramid and a distorted pyramid. The points come from
!   reference coordinates, so the expected result is known. The special
!   cases are zero volume, reversed orientation and extra nodes.

PROGRAM main
USE BaseType, ONLY: ReferencePyramid_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE ReferencePyramid_Method, ONLY: Contains_Point_Pyramid
USE ReferencePyramid_Method, ONLY: RefCoord_Pyramid
USE ReferencePyramid_Method, ONLY: ReferencePyramid
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: inside(3) = [0.4_DFP, 0.4_DFP, 0.3_DFP]
REAL(DFP), PARAMETER :: outside(3) = [0.1_DFP, 0.5_DFP, 0.5_DFP]
!! in the bounding box, beside the pyramid

TYPE(ReferencePyramid_) :: ref
REAL(DFP) :: unit(3, 5), warped(3, 5)

ref = ReferencePyramid(nsd=3_I4B)
unit = RefCoord_Pyramid("UNIT")
warped(:, 1) = [0.1_DFP, -0.2_DFP, 0.0_DFP]
warped(:, 2) = [2.2_DFP, 0.1_DFP, 0.3_DFP]
warped(:, 3) = [1.9_DFP, 2.3_DFP, -0.2_DFP]
warped(:, 4) = [-0.3_DFP, 1.8_DFP, 0.2_DFP]
warped(:, 5) = [1.2_DFP, 0.7_DFP, 1.9_DFP]

! Test 1: simple points in the unit pyramid
CALL OK(Contains_Point_Pyramid(ref, unit, inside), "unit: inside")
CALL OK(.NOT. Contains_Point_Pyramid(ref, unit, outside), "unit: outside")

! Test 2: a grid of reference coordinates
CALL CheckAll(unit, "unit")
CALL CheckAll(warped, "warped")

! Test 3: a pyramid of zero volume contains no point
BLOCK
  REAL(DFP) :: flat(3, 5)

  ! all vertices are in an inclined plane
  flat = unit
  flat(3, :) = 0.1_DFP + 0.3_DFP * unit(1, :) + 0.7_DFP * unit(2, :)
  CALL OK(.NOT. Contains_Point_Pyramid(ref, flat, &
                                       SUM(flat, dim=2) / 5.0_DFP), &
          "zero volume")
END BLOCK

! Test 4: reversed orientation
BLOCK
  INTEGER(I4B), PARAMETER :: order(5) = [1, 4, 3, 2, 5]
  CALL OK(Contains_Point_Pyramid(ref, unit(:, order), inside), &
          "reversed: inside")
  CALL OK(.NOT. Contains_Point_Pyramid(ref, unit(:, order), outside), &
          "reversed: outside")
END BLOCK

! Test 5: only the first five columns matter
BLOCK
  REAL(DFP) :: high(3, 14)
  high = 100.0_DFP
  high(:, 1:5) = unit
  CALL OK(Contains_Point_Pyramid(ref, high, inside), "more nodes: inside")
  CALL OK(.NOT. Contains_Point_Pyramid(ref, high, outside), &
          "more nodes: outside")
END BLOCK

CONTAINS

! Checks a grid of points in the pyramid, and points just outside it.
! The grid has points inside and on all faces, edges and vertices.
SUBROUTINE CheckAll(xij, msg)
  REAL(DFP), INTENT(IN) :: xij(3, 5)
  !! vertex coordinates
  CHARACTER(*), INTENT(IN) :: msg
  !! name of the pyramid
  REAL(DFP), PARAMETER :: grid(4) = [0.0_DFP, 0.25_DFP, 0.75_DFP, 1.0_DFP]
  REAL(DFP), PARAMETER :: centre(3) = [0.5_DFP, 0.5_DFP, 0.5_DFP]
  REAL(DFP), PARAMETER :: gap = 1.0E-3_DFP
  REAL(DFP) :: xi(3)
  INTEGER(I4B) :: ii, jj, kk
  LOGICAL(LGT) :: isin, onFace

  DO kk = 1, 4
    DO jj = 1, 4
      DO ii = 1, 4
        xi = [grid(ii), grid(jj), grid(kk)]
        isin = Contains_Point_Pyramid(ref, xij, Map(xij, xi))
        CALL OK(isin, msg//": in the pyramid")

        onFace = ANY(xi .LE. 0.0_DFP) .OR. ANY(xi .GE. 1.0_DFP)
        IF (onFace) THEN
          ! move the point away from the centre
          xi = xi + gap * (xi - centre)
          isin = Contains_Point_Pyramid(ref, xij, Map(xij, xi))
          CALL OK(.NOT. isin, msg//": just outside")
        END IF
      END DO
    END DO
  END DO
END SUBROUTINE CheckAll

! The point of the pyramid with the reference coordinates xi
PURE FUNCTION Map(xij, xi) RESULT(ans)
  REAL(DFP), INTENT(IN) :: xij(3, 5)
  !! vertex coordinates
  REAL(DFP), INTENT(IN) :: xi(3)
  !! reference coordinates, from 0 to 1
  REAL(DFP) :: ans(3)
  REAL(DFP) :: base(4)

  ! first the base, then the line from the base to the apex
  base = [(1.0_DFP - xi(1)) * (1.0_DFP - xi(2)), &
          xi(1) * (1.0_DFP - xi(2)), &
          xi(1) * xi(2), &
          (1.0_DFP - xi(1)) * xi(2)]
  ans = (1.0_DFP - xi(3)) * MATMUL(xij(:, 1:4), base) + xi(3) * xij(:, 5)
END FUNCTION Map

END PROGRAM main
