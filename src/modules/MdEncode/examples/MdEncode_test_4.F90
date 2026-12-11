!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: MdEncode of vectors with row and column headers

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: LF => CHAR_LF
USE MdEncode_Method, ONLY: MdEncode
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: one column header and one row header per value: a column
BLOCK
  TYPE(String) :: rh(2), ch(1), ans

  rh(1) = "a"
  rh(2) = "b"
  ch(1) = "v"
  ans = MdEncode([10_I4B, 20_I4B], rh=rh, ch=ch)
  CALL OK(IsSame(ans%chars(), &
                 "|  | v |"//LF// &
                 "|  ---  |  ---  |"//LF// &
                 "| a | 10 |"//LF// &
                 "| b | 20 |"//LF//LF), "column with row headers")
END BLOCK

! Test 2: one row header and one column header per value: a row
BLOCK
  TYPE(String) :: rh(1), ch(3), ans

  rh(1) = "r"
  ch(1) = "c1"
  ch(2) = "c2"
  ch(3) = "c3"
  ans = MdEncode([1.5_DFP, 2.5_DFP, 3.5_DFP], rh=rh, ch=ch)
  CALL OK(IsSame(ans%chars(), &
                 "|  | c1 | c2 | c3 | "//LF// &
                 "|  ---  |  ---  |  ---  |  ---  | "//LF// &
                 "| r | 1.5 | 2.5 | 3.5 | "//LF),"row with column headers")
END BLOCK

! Test 3: one blank column header: a row with empty column headers
BLOCK
  TYPE(String) :: rh(1), ch(1), ans

  rh(1) = "r"
  ch(1) = ""
  ans = MdEncode([1_I4B, 2_I4B], rh=rh, ch=ch)
  CALL OK(IsSame(ans%chars(), &
                 "|  |   |   | "//LF// &
                 "|  ---  |  ---  |  ---  | "//LF// &
                 "| r | 1 | 2 | "//LF),"row with a blank column header")
END BLOCK

! Test 4: one column header, number of row headers does not match:
! a column without row headers
BLOCK
  TYPE(String) :: rh(1), ch(1), ans

  rh(1) = "r"
  ch(1) = "v"
  ans = MdEncode([1_I4B, 2_I4B, 3_I4B], rh=rh, ch=ch)
  CALL OK(IsSame(ans%chars(), &
                 "| v |"//LF// &
                 "|  ---  |"//LF// &
                 "| 1 |"//LF// &
                 "| 2 |"//LF// &
                 "| 3 |"//LF//LF), "column without row headers")
END BLOCK

! Test 5: number of column headers does not match: they are left out
BLOCK
  TYPE(String) :: rh(1), ch(2), ans

  rh(1) = "r"
  ch(1) = "c1"
  ch(2) = "c2"
  ans = MdEncode([1_I4B, 2_I4B, 3_I4B], rh=rh, ch=ch)
  CALL OK(IsSame(ans%chars(), &
                 "|  |   |   |   | "//LF// &
                 "|  ---  |  ---  |  ---  |  ---  | "//LF// &
                 "| r | 1 | 2 | 3 | "//LF),"column headers do not match")
END BLOCK

! Test 6: one value with one row header and one column header
BLOCK
  TYPE(String) :: rh(1), ch(1), ans

  rh(1) = "r"
  ch(1) = "v"
  ans = MdEncode([5_I4B], rh=rh, ch=ch)
  CALL OK(IsSame(ans%chars(), &
                 "|  | v |"//LF// &
                 "|  ---  |  ---  |"//LF// &
                 "| r | 5 |"//LF//LF), "vector of size one")
END BLOCK

! Test 7: a vector of String
BLOCK
  TYPE(String) :: val(2), rh(2), ch(1), ans

  val(1) = "one"
  val(2) = "two"
  rh(1) = "a"
  rh(2) = "b"
  ch(1) = "v"
  ans = MdEncode(val, rh=rh, ch=ch)
  CALL OK(IsSame(ans%chars(), &
                 "|  | v |"//LF// &
                 "|  ---  |  ---  |"//LF// &
                 "| a | one |"//LF// &
                 "| b | two |"//LF//LF), "String vector")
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
