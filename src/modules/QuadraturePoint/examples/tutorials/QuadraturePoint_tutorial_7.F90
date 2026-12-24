!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing Display and MdEncode of quadrature points

PROGRAM main
USE BaseType, ONLY: QuadraturePoint_
USE GlobalData, ONLY: DFP
USE QuadraturePoint_Method, ONLY: Display
USE QuadraturePoint_Method, ONLY: Initiate
USE QuadraturePoint_Method, ONLY: MdEncode
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(QuadraturePoint_) :: obj
REAL(DFP) :: pts(3, 2)

pts(:, 1) = [0.1_DFP, 0.2_DFP, 0.5_DFP]
pts(:, 2) = [0.3_DFP, 0.4_DFP, 1.5_DFP]
CALL Initiate(obj=obj, points=pts)

! Test 1: Display prints the points and txi
CALL Display(obj, msg="quadrature points:")

! Test 2: MdEncode gives a markdown table with row and column headers
BLOCK
  TYPE(String) :: md
  md = MdEncode(obj)
  CALL md%Display("MdEncode(quad): ")
END BLOCK

END PROGRAM main
