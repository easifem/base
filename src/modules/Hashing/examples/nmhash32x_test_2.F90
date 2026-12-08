!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing nmhash32x with the verification value of SMHasher
!
! SMHasher hashes the keys `[0, 1, ..., i - 1]` for `i = 0` to 255 with
! the seed `256 - i`. It then hashes these 256 results with seed 0.

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT32
USE GlobalData, ONLY: INT64
USE GlobalData, ONLY: INT8
USE Hashing32, ONLY: nmhash32x
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: the verification value covers keys of 0 to 255 and 1024 bytes
BLOCK
  INTEGER(INT8) :: key(256)
  INTEGER(INT32) :: hashes(256), ans
  INTEGER(I4B) :: ii

  DO ii = 0, 255
    key(ii + 1) = INT(MERGE(ii, ii - 256, ii .LT. 128), INT8)
    hashes(ii + 1) = nmhash32x(key(1:ii), INT(256 - ii, INT32))
  END DO

  ans = nmhash32x(hashes, 0_INT32)
  CALL OK(MODULO(INT(ans, INT64), 2_INT64**32) .EQ. &
          INT(z'A8580227', INT64), &
          "nmhash32x: SMHasher verification value")
END BLOCK

END PROGRAM main
