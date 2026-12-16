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

! Test 1: Display prints a table of the points and weights
CALL Display(obj, msg="quadrature points:")
CALL OK(.TRUE., "Display: runs on a filled object")

! Test 2: MdEncode gives a markdown table with row and column headers
BLOCK
  TYPE(String) :: md

  md = MdEncode(obj)

  CALL OK(INDEX(md%chars(), "`x1`") .GT. 0, "MdEncode: row header x1")
  CALL OK(INDEX(md%chars(), "`x2`") .GT. 0, "MdEncode: row header x2")
  CALL OK(INDEX(md%chars(), "`p2`") .GT. 0, "MdEncode: column header p2")
  CALL OK(INDEX(md%chars(), "w") .GT. 0, "MdEncode: weight row")
END BLOCK

! Test 3: MdEncode of an empty object is an empty string
BLOCK
  TYPE(QuadraturePoint_) :: empty
  TYPE(String) :: md

  md = MdEncode(empty)

  CALL OK(LEN_TRIM(md%chars()) .EQ. 0, "MdEncode: empty object")
END BLOCK

END PROGRAM main
