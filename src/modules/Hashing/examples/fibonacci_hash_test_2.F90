!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Testing fibonacci_hash against 64 bit arithmetic for all nbits
!
! Regression test of issue #860. The old code gave wrong values in a
! build with `USE_Int64`. The default build was not affected.

PROGRAM main
USE GlobalData, ONLY: INT32
USE GlobalData, ONLY: INT64
USE GlobalData, ONLY: MaxInt32
USE Hashing32, ONLY: fibonacci_hash
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(INT32) :: keys(8)

keys = [0_INT32, 1_INT32, 2_INT32, -1_INT32, 7919_INT32, &
        -123456789_INT32, MaxInt32, -MaxInt32]

! Test 1: the hash is the top nbits bits of the 32 bit product
BLOCK
  INTEGER :: nbits
  LOGICAL :: isok
  isok = .TRUE.
  DO nbits = 0, 31
    isok = isok .AND. &
           ALL(fibonacci_hash(keys, nbits) .EQ. Reference(keys, nbits))
  END DO
  CALL OK(isok, "fibonacci_hash: 0 to 31 bits")
END BLOCK

! Test 2: the hash is between 0 and 2**nbits - 1
BLOCK
  INTEGER(INT32) :: hashes(8)
  hashes = fibonacci_hash(keys, 8)
  CALL OK(ALL(hashes .GE. 0 .AND. hashes .LE. 255), &
          "fibonacci_hash: 8 bits, range of the hash")
END BLOCK

CONTAINS

! The product in 64 bit arithmetic, reduced to its low 32 bits
ELEMENTAL FUNCTION Reference(key, nbits) RESULT(ans)
  INTEGER(INT32), INTENT(IN) :: key
  !! the integer to hash
  INTEGER, INTENT(IN) :: nbits
  !! number of bits of the hash value
  INTEGER(INT64) :: ans
  !! expected hash value
  ans = INT(key, INT64) * INT(z'9E3779B9', INT64)
  ans = ISHFT(IAND(ans, INT(z'FFFFFFFF', INT64)), nbits - 32)
END FUNCTION Reference

END PROGRAM main
