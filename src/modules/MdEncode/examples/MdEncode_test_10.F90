!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: MdEncode of empty arrays returns an empty text

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE MdEncode_Method, ONLY: MdEncode
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: an empty vector
BLOCK
  INTEGER(I4B) :: val(0)
  TYPE(String) :: ans

  ans = "old"
  ans = MdEncode(val)
  CALL OK(LEN(ans%chars()) .EQ. 0, "integer vector")
END BLOCK

! Test 2: a matrix with no columns
BLOCK
  REAL(DFP) :: val(2, 0)
  TYPE(String) :: ans

  ans = "old"
  ans = MdEncode(val)
  CALL OK(LEN(ans%chars()) .EQ. 0, "real matrix")
END BLOCK

! Test 3: a matrix with no columns and no headers
BLOCK
  INTEGER(I4B) :: val(2, 0)
  TYPE(String) :: rh(0), ch(0), ans

  ans = "old"
  ans = MdEncode(val, rh=rh, ch=ch)
  CALL OK(LEN(ans%chars()) .EQ. 0, "integer matrix, empty headers")
END BLOCK

! Test 4: rank 3 arrays with no slices
BLOCK
  INTEGER(I4B) :: val(2, 2, 0)
  REAL(DFP) :: rval(2, 2, 0)
  TYPE(String) :: sval(2, 2, 0), ans

  ans = "old"
  ans = MdEncode(val)
  CALL OK(LEN(ans%chars()) .EQ. 0, "integer rank 3")

  ans = "old"
  ans = MdEncode(rval)
  CALL OK(LEN(ans%chars()) .EQ. 0, "real rank 3")

  ans = "old"
  ans = MdEncode(sval)
  CALL OK(LEN(ans%chars()) .EQ. 0, "String rank 3")
END BLOCK

! Test 5: rank 4 arrays with no slices
BLOCK
  INTEGER(I4B) :: val(2, 2, 0, 2)
  REAL(DFP) :: rval(2, 2, 2, 0)
  TYPE(String) :: ans

  ans = "old"
  ans = MdEncode(val)
  CALL OK(LEN(ans%chars()) .EQ. 0, "integer rank 4")

  ans = "old"
  ans = MdEncode(rval)
  CALL OK(LEN(ans%chars()) .EQ. 0, "real rank 4")
END BLOCK

END PROGRAM main
