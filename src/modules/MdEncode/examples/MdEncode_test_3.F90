!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: MdEncode of rank 3 and rank 4 arrays

PROGRAM main
USE GlobalData, ONLY: CHAR_LF2
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE MdEncode_Method, ONLY: MdEncode
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: rank 3, one slice: a title, a blank line and the table
BLOCK
  INTEGER(I4B) :: val(2, 2, 1)
  TYPE(String) :: ans, slice

  val = RESHAPE([1, 2, 3, 4], [2, 2, 1])
  ans = MdEncode(val)
  slice = MdEncode(val(:, :, 1))
  CALL OK(INDEX(ans%chars(), "( :, :,  1 ) = "//CHAR_LF2// &
                slice%chars()) .EQ. 1, "integer rank 3, one slice")
END BLOCK

! Test 2: rank 3, two slices are written in order
BLOCK
  REAL(DFP) :: val(2, 2, 2)
  TYPE(String) :: ans, slice
  INTEGER(I4B) :: ipos, jpos

  val(:, :, 1) = RESHAPE([1.5_DFP, 2.5_DFP, 3.5_DFP, 4.5_DFP], [2, 2])
  val(:, :, 2) = RESHAPE([5.5_DFP, 6.5_DFP, 7.5_DFP, 8.5_DFP], [2, 2])
  ans = MdEncode(val)

  slice = MdEncode(val(:, :, 1))
  ipos = INDEX(ans%chars(), "( :, :,  1 ) = "//CHAR_LF2//slice%chars())
  CALL OK(ipos .EQ. 1, "real rank 3, first slice")

  slice = MdEncode(val(:, :, 2))
  jpos = INDEX(ans%chars(), "( :, :,  2 ) = "//CHAR_LF2//slice%chars())
  CALL OK(jpos .GT. ipos, "real rank 3, second slice")
END BLOCK

! Test 3: rank 3 array of String
BLOCK
  TYPE(String) :: val(1, 2, 1), ans, slice

  val(1, 1, 1) = "one"
  val(1, 2, 1) = "two"
  ans = MdEncode(val)
  slice = MdEncode(val(:, :, 1))
  CALL OK(INDEX(ans%chars(), "( :, :,  1 ) = "//CHAR_LF2// &
                slice%chars()) .EQ. 1, "String rank 3")
END BLOCK

! Test 4: rank 4, every slice is written, the third index runs fastest
BLOCK
  INTEGER(I4B) :: val(1, 2, 2, 2), ii
  INTEGER(I4B) :: pos(4)
  TYPE(String) :: ans

  val = RESHAPE([(ii, ii=1, 8)], [1, 2, 2, 2])
  ans = MdEncode(val)
  pos(1) = INDEX(ans%chars(), "( :, :,  1, 1 ) = "//CHAR_LF2)
  pos(2) = INDEX(ans%chars(), "( :, :,  2, 1 ) = "//CHAR_LF2)
  pos(3) = INDEX(ans%chars(), "( :, :,  1, 2 ) = "//CHAR_LF2)
  pos(4) = INDEX(ans%chars(), "( :, :,  2, 2 ) = "//CHAR_LF2)

  CALL OK(pos(1) .EQ. 1, "rank 4, first title is at the start")
  CALL OK(ALL(pos(2:4) .GT. pos(1:3)), "rank 4, order of the titles")
END BLOCK

! Test 5: rank 4, each title is followed by the table of its slice
BLOCK
  REAL(DFP) :: val(2, 1, 1, 2)
  TYPE(String) :: ans, slice

  val(:, 1, 1, 1) = [1.5_DFP, 2.5_DFP]
  val(:, 1, 1, 2) = [3.5_DFP, 4.5_DFP]
  ans = MdEncode(val)

  slice = MdEncode(val(:, :, 1, 1))
  CALL OK(INDEX(ans%chars(), "( :, :,  1, 1 ) = "//CHAR_LF2// &
                slice%chars()) .EQ. 1, "real rank 4, first slice")

  slice = MdEncode(val(:, :, 1, 2))
  CALL OK(INDEX(ans%chars(), "( :, :,  1, 2 ) = "//CHAR_LF2// &
                slice%chars()) .GT. 1, "real rank 4, second slice")
END BLOCK

! Test 6: rank 4 array of String
BLOCK
  TYPE(String) :: val(1, 1, 1, 1), ans, slice

  val(1, 1, 1, 1) = "one"
  ans = MdEncode(val)
  slice = MdEncode(val(:, :, 1, 1))
  CALL OK(INDEX(ans%chars(), "( :, :,  1, 1 ) = "//CHAR_LF2// &
                slice%chars()) .EQ. 1, "String rank 4")
END BLOCK

END PROGRAM main
