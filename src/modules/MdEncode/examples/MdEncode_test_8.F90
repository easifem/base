!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: MdEncode of matrices with column headers only

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: LF => CHAR_LF
USE MdEncode_Method, ONLY: MdEncode
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(String) :: rh(1), ch(2)

rh(1) = ""
ch(1) = "c1"
ch(2) = "c2"

! Test 1: every row starts with a pipe
BLOCK
  INTEGER(I4B) :: val(3, 2)
  TYPE(String) :: ans

  val(1, :) = [1, 2]
  val(2, :) = [3, 4]
  val(3, :) = [5, 6]
  ans = MdEncode(val, rh=rh, ch=ch)
  CALL OK(IsSame(ans%chars(), &
                 "| c1 | c2 | "//LF// &
                 "|  ---  |  ---  | "//LF// &
                 "| 1 | 2 | "//LF// &
                 "| 3 | 4 | "//LF// &
                 "| 5 | 6 | "//LF//LF), "integer, full table")
END BLOCK

! Test 2: an empty first cell stays in the first column
BLOCK
  TYPE(String) :: val(2, 2), ans

  val(1, 1) = "a"
  val(1, 2) = "b"
  val(2, 1) = ""
  val(2, 2) = "d"
  ans = MdEncode(val, rh=rh, ch=ch)
  CALL OK(IsSame(ans%chars(), &
                 "| c1 | c2 | "//LF// &
                 "|  ---  |  ---  | "//LF// &
                 "| a | b | "//LF// &
                 "|  | d | "//LF//LF), "String, empty first cell")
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
