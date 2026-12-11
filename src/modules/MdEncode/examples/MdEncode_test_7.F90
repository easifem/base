!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: MdEncode with headers when there is no row header

PROGRAM main
USE GlobalData, ONLY: CHAR_LF
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE MdEncode_Method, ONLY: MdEncode
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(String) :: rh(0), ch(3), noch(0), blankch(1)

ch(1) = "c1"
ch(2) = "c2"
ch(3) = "c3"
blankch(1) = " "

! Test 1: one row with column headers, the row label is blank
BLOCK
  TYPE(String) :: ans

  ans = MdEncode([1_I4B, 2_I4B, 3_I4B], rh=rh, ch=ch)
  CALL OK(INDEX(ans%chars(), "c1 | c2 | c3 | "//CHAR_LF) .GT. 0, &
          "integer vector, column headers")
  CALL OK(INDEX(ans%chars(), &
                CHAR_LF//"|  | 1 | 2 | 3 | "//CHAR_LF) .GT. 0, &
          "integer vector, blank row label")
END BLOCK

! Test 2: no row header and no column header
BLOCK
  TYPE(String) :: ans

  ans = MdEncode([1.5_DFP, 2.5_DFP], rh=rh, ch=noch)
  CALL OK(INDEX(ans%chars(), &
                CHAR_LF//"|  | 1.5 | 2.5 | "//CHAR_LF) .GT. 0, &
          "real vector, empty ch, blank row label")
END BLOCK

! Test 3: no row header and one blank column header
BLOCK
  TYPE(String) :: ans

  ans = MdEncode([1_I4B, 2_I4B], rh=rh, ch=blankch)
  CALL OK(INDEX(ans%chars(), CHAR_LF//"|  | 1 | 2 | "//CHAR_LF) .GT. 0, &
          "integer vector, blank ch, blank row label")
END BLOCK

! Test 4: a matrix with one row has no column for the row labels
BLOCK
  INTEGER(I4B) :: val(1, 3)
  TYPE(String) :: ans

  val(1, :) = [1, 2, 3]
  ans = MdEncode(val, rh=rh, ch=ch)
  CALL OK(INDEX(ans%chars(), "| c1 | c2 | c3 | "//CHAR_LF) .EQ. 1, &
          "matrix with one row, column headers")
  CALL OK(INDEX(ans%chars(), CHAR_LF//"| 1 | 2 | 3 | "//CHAR_LF) .GT. 0, &
          "matrix with one row, no row label")
END BLOCK

END PROGRAM main
