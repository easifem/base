!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: MdEncode of vectors and matrices without headers

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: LF => CHAR_LF
USE MdEncode_Method, ONLY: MdEncode
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: an integer vector gives a table with one row
BLOCK
  TYPE(String) :: ans

  ans = MdEncode([1_I4B, 2_I4B, 3_I4B])
  CALL OK(IsSame(ans%chars(), &
                 "|  |  |  | "//LF// &
                 "|  --- |  --- |  --- | "//LF// &
                 "| 1 | 2 | 3 | "//LF), "integer vector")
END BLOCK

! Test 2: a real vector
BLOCK
  TYPE(String) :: ans

  ans = MdEncode([1.5_DFP, -2.25_DFP])
  CALL OK(IsSame(ans%chars(), &
                 "|  |  | "//LF// &
                 "|  --- |  --- | "//LF// &
                 "| 1.5 | -2.25 | "//LF), "real vector")
END BLOCK

! Test 3: a vector of String
BLOCK
  TYPE(String) :: val(2), ans

  val(1) = "one"
  val(2) = "two"
  ans = MdEncode(val)
  CALL OK(IsSame(ans%chars(), &
                 "|  |  | "//LF// &
                 "|  --- |  --- | "//LF// &
                 "| one | two | "//LF), "String vector")
END BLOCK

! Test 4: a vector of size one
BLOCK
  TYPE(String) :: ans

  ans = MdEncode([5_I4B])
  CALL OK(IsSame(ans%chars(), &
                 "|  | "//LF// &
                 "|  --- | "//LF// &
                 "| 5 | "//LF), "vector of size one")
END BLOCK

! Test 5: an integer matrix gives one table row for each matrix row
BLOCK
  INTEGER(I4B) :: val(2, 3)
  TYPE(String) :: ans

  val(1, :) = [1, 2, 3]
  val(2, :) = [4, 5, 6]
  ans = MdEncode(val)
  CALL OK(IsSame(ans%chars(), &
                 "|  |  |  | "//LF// &
                 "|  --- |  --- |  --- | "//LF// &
                 "| 1 | 2 | 3 | "//LF// &
                 "| 4 | 5 | 6 | "//LF), "integer matrix")
END BLOCK

! Test 6: a real matrix
BLOCK
  REAL(DFP) :: val(2, 2)
  TYPE(String) :: ans

  val(1, :) = [1.5_DFP, 2.5_DFP]
  val(2, :) = [-0.5_DFP, 4.0_DFP]
  ans = MdEncode(val)
  CALL OK(IsSame(ans%chars(), &
                 "|  |  | "//LF// &
                 "|  --- |  --- | "//LF// &
                 "| 1.5 | 2.5 | "//LF// &
                 "| -0.5 | 4 | "//LF), "real matrix")
END BLOCK

! Test 7: a matrix of String
BLOCK
  TYPE(String) :: val(2, 1), ans

  val(1, 1) = "one"
  val(2, 1) = "two"
  ans = MdEncode(val)
  CALL OK(IsSame(ans%chars(), &
                 "|  | "//LF// &
                 "|  --- | "//LF// &
                 "| one | "//LF// &
                 "| two | "//LF), "String matrix")
END BLOCK

! Test 8: a matrix with one row is the same as a vector
BLOCK
  INTEGER(I4B) :: val(1, 3)
  TYPE(String) :: ans, vec

  val(1, :) = [7, 8, 9]
  ans = MdEncode(val)
  vec = MdEncode(val(1, :))
  CALL OK(IsSame(ans%chars(), vec%chars()), "matrix with one row")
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
