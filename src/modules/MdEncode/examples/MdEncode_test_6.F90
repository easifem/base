!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: MdEncode writes a blank line between the slices of an array

PROGRAM main
USE GlobalData, ONLY: CHAR_LF
USE GlobalData, ONLY: CHAR_LF2
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE MdEncode_Method, ONLY: MdEncode
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: integer rank 3, a blank line follows each table
BLOCK
  INTEGER(I4B) :: val(1, 2, 2)
  TYPE(String) :: ans, slice1, slice2

  val = RESHAPE([1, 2, 3, 4], [1, 2, 2])
  ans = MdEncode(val)
  slice1 = MdEncode(val(:, :, 1))
  slice2 = MdEncode(val(:, :, 2))

  CALL OK(ans%chars() .EQ. &
          "( :, :,  1 ) = "//CHAR_LF2//slice1%chars()//CHAR_LF// &
          "( :, :,  2 ) = "//CHAR_LF2//slice2%chars()//CHAR_LF, &
          "integer rank 3, full text")
  CALL OK(INDEX(ans%chars(), CHAR_LF2//"( :, :,  2 ) = ") .GT. 0, &
          "integer rank 3, blank line before the second title")
END BLOCK

! Test 2: real rank 3
BLOCK
  REAL(DFP) :: val(2, 1, 2)
  TYPE(String) :: ans

  val = RESHAPE([1.5_DFP, 2.5_DFP, 3.5_DFP, 4.5_DFP], [2, 1, 2])
  ans = MdEncode(val)
  CALL OK(INDEX(ans%chars(), CHAR_LF2//"( :, :,  2 ) = ") .GT. 0, &
          "real rank 3, blank line before the second title")
END BLOCK

! Test 3: String rank 3
BLOCK
  TYPE(String) :: val(1, 1, 2), ans

  val(1, 1, 1) = "one"
  val(1, 1, 2) = "two"
  ans = MdEncode(val)
  CALL OK(INDEX(ans%chars(), CHAR_LF2//"( :, :,  2 ) = ") .GT. 0, &
          "String rank 3, blank line before the second title")
END BLOCK

! Test 4: integer rank 4, a blank line before each title but the first
BLOCK
  INTEGER(I4B) :: val(1, 2, 2, 2), ii
  TYPE(String) :: ans

  val = RESHAPE([(ii, ii=1, 8)], [1, 2, 2, 2])
  ans = MdEncode(val)
  CALL OK(INDEX(ans%chars(), CHAR_LF2//"( :, :,  2, 1 ) = ") .GT. 0, &
          "integer rank 4, blank line before the second title")
  CALL OK(INDEX(ans%chars(), CHAR_LF2//"( :, :,  1, 2 ) = ") .GT. 0, &
          "integer rank 4, blank line before the third title")
  CALL OK(INDEX(ans%chars(), CHAR_LF2//"( :, :,  2, 2 ) = ") .GT. 0, &
          "integer rank 4, blank line before the fourth title")
END BLOCK

! Test 5: real rank 4
BLOCK
  REAL(DFP) :: val(1, 1, 1, 2)
  TYPE(String) :: ans

  val = RESHAPE([1.5_DFP, 2.5_DFP], [1, 1, 1, 2])
  ans = MdEncode(val)
  CALL OK(INDEX(ans%chars(), CHAR_LF2//"( :, :,  1, 2 ) = ") .GT. 0, &
          "real rank 4, blank line before the second title")
END BLOCK

! Test 6: String rank 4
BLOCK
  TYPE(String) :: val(1, 1, 1, 2), ans

  val(1, 1, 1, 1) = "one"
  val(1, 1, 1, 2) = "two"
  ans = MdEncode(val)
  CALL OK(INDEX(ans%chars(), CHAR_LF2//"( :, :,  1, 2 ) = ") .GT. 0, &
          "String rank 4, blank line before the second title")
END BLOCK

END PROGRAM main
