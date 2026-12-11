!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: MdEncode with headers of matrices with one row or one column

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: LF => CHAR_LF
USE MdEncode_Method, ONLY: MdEncode
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: col(3, 1), row(1, 3)
TYPE(String) :: rh(3), ch(3), noch(0)

col(:, 1) = [1, 2, 3]
row(1, :) = [1, 2, 3]
rh(1) = "r1"
rh(2) = "r2"
rh(3) = "r3"
ch(1) = "c1"
ch(2) = "c2"
ch(3) = "c3"

! Test 1: one column, no column headers: every row keeps its label
BLOCK
  TYPE(String) :: ans

  ans = MdEncode(col, rh=rh, ch=noch)
  CALL OK(IsSame(ans%chars(), &
                 "|  |   | "//LF// &
                 "|  ---  |  ---  | "//LF// &
                 "| r1 | 1 | "//LF// &
                 "| r2 | 2 | "//LF// &
                 "| r3 | 3 | "//LF//LF), "one column, no ch")
END BLOCK

! Test 2: one column, extra column headers are skipped
BLOCK
  TYPE(String) :: ans

  ans = MdEncode(col, rh=rh, ch=ch)
  CALL OK(IsSame(ans%chars(), &
                 "|  | c1 | "//LF// &
                 "|  ---  |  ---  | "//LF// &
                 "| r1 | 1 | "//LF// &
                 "| r2 | 2 | "//LF// &
                 "| r3 | 3 | "//LF//LF), "one column, extra ch")
END BLOCK

! Test 3: one row, too few column headers: they are left out
BLOCK
  TYPE(String) :: ans

  ans = MdEncode(row, rh=rh(1:1), ch=ch(1:1))
  CALL OK(IsSame(ans%chars(), &
                 "|  |   |   |   | "//LF// &
                 "|  ---  |  ---  |  ---  |  ---  | "//LF// &
                 "| r1 | 1 | 2 | 3 | "//LF//LF), "one row, too few ch")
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
