!> author: Vikas Sharma, Ph.D.
! date: 2026-12-25
! summary: Contains_Point_Line for special cases
!
! Description:
!   Covers a line of zero length, the size of the line, the order of the
!   end points and `xij` with fewer rows than `nsd`.

PROGRAM main
USE BaseType, ONLY: ReferenceLine_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE ReferenceLine_Method, ONLY: Contains_Point_Line
USE ReferenceLine_Method, ONLY: ReferenceLine
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(ReferenceLine_) :: ref2, ref3

ref2 = ReferenceLine(nsd=2_I4B)
ref3 = ReferenceLine(nsd=3_I4B)

! Test 1: a line of zero length contains no point
BLOCK
  REAL(DFP) :: xij(2, 2)
  xij = 1.0_DFP
  CALL OK(.NOT. Contains_Point_Line(ref2, xij, [1.0_DFP, 1.0_DFP]), &
          "zero length")
END BLOCK

! Test 2: the tolerance follows the length of the line
BLOCK
  REAL(DFP), PARAMETER :: scales(3) = [1.0E-6_DFP, 1.0_DFP, 1.0E+6_DFP]
  REAL(DFP) :: xij(2, 2), a(2), b(2)
  INTEGER(I4B) :: ii

  a = [0.3_DFP, 0.4_DFP]
  b = [0.3_DFP, 0.401_DFP]
  DO ii = 1, SIZE(scales)
    xij(:, 1) = 0.0_DFP
    xij(:, 2) = scales(ii) * [3.0_DFP, 4.0_DFP]
    CALL OK(Contains_Point_Line(ref2, xij, scales(ii) * a), &
            "scaled line: inside")
    CALL OK(.NOT. Contains_Point_Line(ref2, xij, scales(ii) * b), &
            "scaled line: beside the line")
  END DO
END BLOCK

! Test 3: the order of the end points does not matter
BLOCK
  REAL(DFP) :: xij(2, 2)
  xij(:, 1) = [4.0_DFP, 5.0_DFP]
  xij(:, 2) = [1.0_DFP, 1.0_DFP]
  CALL OK(Contains_Point_Line(ref2, xij, [2.5_DFP, 3.0_DFP]), &
          "reversed line: inside")
  CALL OK(.NOT. Contains_Point_Line(ref2, xij, [7.0_DFP, 9.0_DFP]), &
          "reversed line: outside")
END BLOCK

! Test 4: the coordinates of a reference line have 1 row, also for nsd = 3
BLOCK
  CALL OK(SIZE(ref3%xij, 1) .EQ. 1, "reference line: xij has 1 row")
  CALL OK(Contains_Point_Line(ref3, ref3%xij, &
                              [0.5_DFP, 0.0_DFP, 0.0_DFP]), &
          "reference line: inside")
  CALL OK(.NOT. Contains_Point_Line(ref3, ref3%xij, &
                                    [0.5_DFP, 0.0_DFP, 0.1_DFP]), &
          "reference line: beside the line")
END BLOCK

END PROGRAM main
