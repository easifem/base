!> author: Vikas Sharma, Ph.D.
! date: 2026-12-25
! summary: Contains_Point_Line for lines in 1D, 2D and 3D
!
! Description:
!   A point is in the line if it is on the segment between the two end
!   points. The end points are in the line.

PROGRAM main
USE BaseType, ONLY: ReferenceLine_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE ReferenceLine_Method, ONLY: Contains_Point_Line
USE ReferenceLine_Method, ONLY: ReferenceLine
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: 1D line from 1 to 3
BLOCK
  TYPE(ReferenceLine_) :: ref
  REAL(DFP) :: xij(1, 2)

  ref = ReferenceLine(nsd=1_I4B)
  xij(1, :) = [1.0_DFP, 3.0_DFP]
  CALL OK(Contains_Point_Line(ref, xij, [2.5_DFP]), "1D: inside")
  CALL OK(Contains_Point_Line(ref, xij, [1.0_DFP]), "1D: first end point")
  CALL OK(Contains_Point_Line(ref, xij, [3.0_DFP]), "1D: second end point")
  CALL OK(.NOT. Contains_Point_Line(ref, xij, [0.9_DFP]), &
          "1D: before the first end point")
  CALL OK(.NOT. Contains_Point_Line(ref, xij, [3.1_DFP]), &
          "1D: after the second end point")
END BLOCK

! Test 2: 2D line from (1, 1) to (4, 5)
BLOCK
  TYPE(ReferenceLine_) :: ref
  REAL(DFP) :: xij(2, 2)

  ref = ReferenceLine(nsd=2_I4B)
  xij(:, 1) = [1.0_DFP, 1.0_DFP]
  xij(:, 2) = [4.0_DFP, 5.0_DFP]
  CALL OK(Contains_Point_Line(ref, xij, [2.5_DFP, 3.0_DFP]), "2D: middle")
  CALL OK(Contains_Point_Line(ref, xij, xij(:, 1)), "2D: first end point")
  CALL OK(Contains_Point_Line(ref, xij, xij(:, 2)), "2D: second end point")
  CALL OK(.NOT. Contains_Point_Line(ref, xij, [2.5_DFP, 3.1_DFP]), &
          "2D: beside the line")
  CALL OK(.NOT. Contains_Point_Line(ref, xij, [7.0_DFP, 9.0_DFP]), &
          "2D: on the line, but after the second end point")
END BLOCK

! Test 3: 3D line from (1, 1, 1) to (2, 3, 3)
BLOCK
  TYPE(ReferenceLine_) :: ref
  REAL(DFP) :: xij(3, 2)

  ref = ReferenceLine(nsd=3_I4B)
  xij(:, 1) = [1.0_DFP, 1.0_DFP, 1.0_DFP]
  xij(:, 2) = [2.0_DFP, 3.0_DFP, 3.0_DFP]
  CALL OK(Contains_Point_Line(ref, xij, [1.25_DFP, 1.5_DFP, 1.5_DFP]), &
          "3D: inside")
  CALL OK(Contains_Point_Line(ref, xij, xij(:, 1)), "3D: first end point")
  CALL OK(Contains_Point_Line(ref, xij, xij(:, 2)), "3D: second end point")
  CALL OK(.NOT. Contains_Point_Line(ref, xij, &
                                    [1.25_DFP, 1.5_DFP, 1.6_DFP]), &
          "3D: beside the line")
  CALL OK(.NOT. Contains_Point_Line(ref, xij, &
                                    [0.0_DFP, -1.0_DFP, -1.0_DFP]), &
          "3D: on the line, but before the first end point")
END BLOCK

END PROGRAM main
