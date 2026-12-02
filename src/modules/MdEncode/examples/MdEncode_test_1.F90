!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: MdEncode of scalars

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE MdEncode_Method, ONLY: MdEncode
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: integers have no blanks around them
BLOCK
  TYPE(String) :: ans

  ans = MdEncode(42_I4B)
  CALL OK(IsSame(ans%chars(), "42"), "positive integer")

  ans = MdEncode(0_I4B)
  CALL OK(IsSame(ans%chars(), "0"), "integer zero")

  ans = MdEncode(-7_I4B)
  CALL OK(IsSame(ans%chars(), "-7"), "negative integer")
END BLOCK

! Test 2: reals have no trailing zeros
BLOCK
  TYPE(String) :: ans

  ans = MdEncode(1.5_DFP)
  CALL OK(IsSame(ans%chars(), "1.5"), "positive real")

  ans = MdEncode(-2.25_DFP)
  CALL OK(IsSame(ans%chars(), "-2.25"), "negative real")

  ans = MdEncode(0.0_DFP)
  CALL OK(IsSame(ans%chars(), "0"), "real zero")
END BLOCK

! Test 3: the default real format keeps five significant digits
BLOCK
  TYPE(String) :: ans

  ans = MdEncode(3.14159265_DFP)
  CALL OK(IsSame(ans%chars(), "3.1416"), "real with many digits")
END BLOCK

! Test 4: trailing blanks of a character value are removed
BLOCK
  TYPE(String) :: ans

  ans = MdEncode("hello   ")
  CALL OK(IsSame(ans%chars(), "hello"), "character is trimmed")

  ans = MdEncode("  a b")
  CALL OK(IsSame(ans%chars(), "  a b"), "leading blanks are kept")

  ans = MdEncode("")
  CALL OK(IsSame(ans%chars(), ""), "empty character")
END BLOCK

! Test 5: a String is copied
BLOCK
  TYPE(String) :: val, ans

  val = "hello"
  ans = MdEncode(val)
  CALL OK(IsSame(ans%chars(), "hello"), "String")
END BLOCK

! Test 6: a String which has no value gives an empty text
BLOCK
  TYPE(String) :: val, ans

  ans = MdEncode(val)
  CALL OK(IsSame(ans%chars(), ""), "String without a value")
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
