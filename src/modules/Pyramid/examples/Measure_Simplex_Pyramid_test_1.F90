!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing Measure_Simplex_Pyramid

PROGRAM main
USE BaseType, ONLY: ReferencePyramid_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE ReferencePyramid_Method, ONLY: Measure_Simplex_Pyramid
USE ReferencePyramid_Method, ONLY: ReferencePyramid
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(ReferencePyramid_) :: obj
REAL(DFP) :: xij(3, 5)

! Biunit pyramid: base area 4, height 1
xij(:, 1) = [-1.0_DFP, -1.0_DFP, 0.0_DFP]
xij(:, 2) = [1.0_DFP, -1.0_DFP, 0.0_DFP]
xij(:, 3) = [1.0_DFP, 1.0_DFP, 0.0_DFP]
xij(:, 4) = [-1.0_DFP, 1.0_DFP, 0.0_DFP]
xij(:, 5) = [0.0_DFP, 0.0_DFP, 1.0_DFP]

obj = ReferencePyramid(nsd=3_I4B, xij=xij)

! Test 1: volume = base area * height / 3 = 4/3
BLOCK
  REAL(DFP) :: vol
  vol = Measure_Simplex_Pyramid(obj, xij)
  CALL OK(ABS(vol - 4.0_DFP / 3.0_DFP) < 1.0E-10_DFP, &
          "Measure_Simplex_Pyramid: biunit pyramid")
END BLOCK

! Test 2: scaling all coordinates by 2 scales the volume by 8
BLOCK
  REAL(DFP) :: vol, xij2(3, 5)
  xij2 = 2.0_DFP * xij
  vol = Measure_Simplex_Pyramid(obj, xij2)
  CALL OK(ABS(vol - 32.0_DFP / 3.0_DFP) < 1.0E-10_DFP, &
          "Measure_Simplex_Pyramid: scaled pyramid")
END BLOCK
END PROGRAM main
