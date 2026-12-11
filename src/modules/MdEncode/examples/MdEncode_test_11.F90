!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: MdEncode writes the same text in overloads that match

PROGRAM main
USE GlobalData, ONLY: CHAR_LF
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE MdEncode_Method, ONLY: MdEncode
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: a String and a CHARACTER lose their trailing blanks
BLOCK
  TYPE(String) :: val, ans1, ans2

  val = "x  "
  ans1 = MdEncode(val)
  ans2 = MdEncode("x  ")
  CALL OK(IsSame(ans1%chars(), "x"), "String is trimmed")
  CALL OK(IsSame(ans1%chars(), ans2%chars()), "String and CHARACTER")

  val = "  x"
  ans1 = MdEncode(val)
  CALL OK(IsSame(ans1%chars(), "  x"), "leading blanks are kept")

  val = "   "
  ans1 = MdEncode(val)
  CALL OK(IsSame(ans1%chars(), ""), "blank String")
END BLOCK

! Test 2: String entries of a table lose their trailing blanks
BLOCK
  TYPE(String) :: val(2), ans

  val(1) = "a  "
  val(2) = "b"
  ans = MdEncode(val)
  CALL OK(INDEX(ans%chars(), CHAR_LF//"| a | b | "//CHAR_LF) .GT. 0, &
          "String vector")
END BLOCK

! Test 3: a vector in one row has the text of a matrix with one row.
! The text of the matrix has one more line feed at its end.
BLOCK
  INTEGER(I4B) :: val(1, 3)
  TYPE(String) :: rh(1), ch(3), noch(0), vec, mat

  val(1, :) = [1, 2, 3]
  rh(1) = "r"
  ch(1) = "c1"
  ch(2) = "c2"
  ch(3) = "c3"

  vec = MdEncode(val(1, :), rh=rh, ch=ch)
  mat = MdEncode(val, rh=rh, ch=ch)
  CALL OK(IsSame(vec%chars()//CHAR_LF, mat%chars()), "both headers")

  vec = MdEncode(val(1, :), rh=rh, ch=noch)
  mat = MdEncode(val, rh=rh, ch=noch)
  CALL OK(IsSame(vec%chars()//CHAR_LF, mat%chars()), "row header only")
END BLOCK

CONTAINS

! The operator .EQ. ignores trailing blanks, so compare lengths too
PURE FUNCTION IsSame(a, b) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: a
  CHARACTER(*), INTENT(IN) :: b
  LOGICAL(LGT) :: ans
  ans = (LEN(a) .EQ. LEN(b)) .AND. (a .EQ. b)
END FUNCTION IsSame

END PROGRAM main
