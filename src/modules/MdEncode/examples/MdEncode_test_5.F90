!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: MdEncode of matrices with row and column headers

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: LF => CHAR_LF
USE MdEncode_Method, ONLY: MdEncode
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: val(2, 2)
TYPE(String) :: rh(2), ch(2)

val(1, :) = [1, 2]
val(2, :) = [3, 4]
rh(1) = "r1"
rh(2) = "r2"
ch(1) = "c1"
ch(2) = "c2"

! Test 1: row headers and column headers
BLOCK
  TYPE(String) :: ans

  ans = MdEncode(val, rh=rh, ch=ch)
  CALL OK(IsSame(ans%chars(), &
                 "|  | c1 | c2 | "//LF// &
                 "|  ---  |  ---  |  ---  | "//LF// &
                 "| r1 | 1 | 2 | "//LF// &
                 "| r2 | 3 | 4 | "//LF//LF), "integer, both headers")
END BLOCK

! Test 2: too few column headers: they are left out
BLOCK
  TYPE(String) :: ans

  ans = MdEncode(val, rh=rh, ch=ch(1:1))
  CALL OK(IsSame(ans%chars(), &
                 "|  |   |   | "//LF// &
                 "|  ---  |  ---  |  ---  | "//LF// &
                 "| r1 | 1 | 2 | "//LF// &
                 "| r2 | 3 | 4 | "//LF//LF), "only row headers")
END BLOCK

! Test 3: too few row headers: the table has no header column
BLOCK
  TYPE(String) :: ans

  ans = MdEncode(val, rh=rh(1:1), ch=ch)
  CALL OK(INDEX(ans%chars(), &
                "| c1 | c2 | "//LF// &
                "|  ---  |  ---  | "//LF// &
                "| 1 | 2 | "//LF) .EQ. 1, "only column headers")
  CALL OK(INDEX(ans%chars(), "r1") .EQ. 0, "row header is left out")
END BLOCK

! Test 4: too few headers of both kinds: same as no headers
BLOCK
  TYPE(String) :: ans, noHeader

  ans = MdEncode(val, rh=rh(1:1), ch=ch(1:1))
  noHeader = MdEncode(val)
  CALL OK(IsSame(ans%chars(), noHeader%chars()), "no headers")
END BLOCK

! Test 5: extra headers are ignored
BLOCK
  TYPE(String) :: rh3(3), ch3(3), ans, ans0

  rh3(1:2) = rh
  rh3(3) = "r3"
  ch3(1:2) = ch
  ch3(3) = "c3"
  ans = MdEncode(val, rh=rh3, ch=ch3)
  ans0 = MdEncode(val, rh=rh, ch=ch)
  CALL OK(IsSame(ans%chars(), ans0%chars()), "extra headers")
END BLOCK

! Test 6: a real matrix
BLOCK
  REAL(DFP) :: rval(2, 2)
  TYPE(String) :: ans

  rval(1, :) = [1.5_DFP, 2.5_DFP]
  rval(2, :) = [-0.5_DFP, 4.0_DFP]
  ans = MdEncode(rval, rh=rh, ch=ch)
  CALL OK(IsSame(ans%chars(), &
                 "|  | c1 | c2 | "//LF// &
                 "|  ---  |  ---  |  ---  | "//LF// &
                 "| r1 | 1.5 | 2.5 | "//LF// &
                 "| r2 | -0.5 | 4 | "//LF//LF), "real, both headers")
END BLOCK

! Test 7: a matrix of String
BLOCK
  TYPE(String) :: sval(2, 2), ans

  sval(1, 1) = "a"
  sval(1, 2) = "b"
  sval(2, 1) = "c"
  sval(2, 2) = "d"
  ans = MdEncode(sval, rh=rh, ch=ch)
  CALL OK(IsSame(ans%chars(), &
                 "|  | c1 | c2 | "//LF// &
                 "|  ---  |  ---  |  ---  | "//LF// &
                 "| r1 | a | b | "//LF// &
                 "| r2 | c | d | "//LF//LF), "String, both headers")
END BLOCK

! Test 8: a matrix with one row is the same as a vector
BLOCK
  INTEGER(I4B) :: row(1, 2)
  TYPE(String) :: ans, vec

  row(1, :) = [1, 2]
  ans = MdEncode(row, rh=rh(1:1), ch=ch)
  vec = MdEncode(row(1, :), rh=rh(1:1), ch=ch)
  CALL OK(IsSame(ans%chars(), vec%chars()), "matrix with one row")
  CALL OK(INDEX(ans%chars(), "| r1 |1 |2 |") .GT. 0, &
          "values are in one row")
END BLOCK

! Test 9: a matrix with one column is the same as a vector
BLOCK
  INTEGER(I4B) :: col(2, 1)
  TYPE(String) :: ans, vec

  col(:, 1) = [1, 2]
  ans = MdEncode(col, rh=rh, ch=ch(1:1))
  vec = MdEncode(col(:, 1), rh=rh, ch=ch(1:1))
  CALL OK(IsSame(ans%chars(), vec%chars()), "matrix with one column")
  CALL OK(INDEX(ans%chars(), "| r1 | 1 |"//LF//"| r2 | 2 |") .GT. 0, &
          "values are in one column")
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
