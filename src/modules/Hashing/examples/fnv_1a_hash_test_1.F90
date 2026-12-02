!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing fnv_1a_hash with the published FNV-1a test vectors
!
! The expected values are unsigned 32 bit numbers. `Hash32` converts
! them to the signed integers that the hash functions return.

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT16
USE GlobalData, ONLY: INT32
USE GlobalData, ONLY: INT64
USE GlobalData, ONLY: INT8
USE Hashing32, ONLY: fnv_1_hash
USE Hashing32, ONLY: fnv_1a_hash
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: an empty key gives the offset basis
BLOCK
  INTEGER(INT8) :: key(0)
  INTEGER(I4B) :: keyI4B(0)
  CALL OK(fnv_1a_hash("") .EQ. Hash32(INT(z'811C9DC5', INT64)), &
          "fnv_1a_hash: empty string")
  CALL OK(fnv_1a_hash(key) .EQ. Hash32(INT(z'811C9DC5', INT64)), &
          "fnv_1a_hash: empty INT8 key")
  CALL OK(fnv_1a_hash(keyI4B) .EQ. Hash32(INT(z'811C9DC5', INT64)), &
          "fnv_1a_hash: empty I4B key")
END BLOCK

! Test 2: published values of short strings
BLOCK
  CALL OK(fnv_1a_hash("a") .EQ. Hash32(INT(z'E40C292C', INT64)), &
          "fnv_1a_hash: string a")
  CALL OK(fnv_1a_hash("b") .EQ. Hash32(INT(z'E70C2DE5', INT64)), &
          "fnv_1a_hash: string b")
  CALL OK(fnv_1a_hash("foobar") .EQ. Hash32(INT(z'BF9CF968', INT64)), &
          "fnv_1a_hash: string foobar")
END BLOCK

! Test 3: a character key and its bytes give the same hash
BLOCK
  INTEGER(INT8) :: key(6)
  key = INT([102, 111, 111, 98, 97, 114], INT8)
  CALL OK(fnv_1a_hash(key) .EQ. fnv_1a_hash("foobar"), &
          "fnv_1a_hash: bytes of foobar")
END BLOCK

! Test 4: a wide integer key and its bytes give the same hash
BLOCK
  INTEGER(I4B) :: key(3)
  INTEGER(INT16) :: key16(3)
  INTEGER(INT32) :: key32(3)
  INTEGER(INT64) :: key64(2)

  key = [1_I4B, -2_I4B, 1000000_I4B]
  CALL OK(fnv_1a_hash(key) .EQ. &
          fnv_1a_hash(TRANSFER(key, [0_INT8])), &
          "fnv_1a_hash: I4B key and its bytes")

  key16 = [1_INT16, -2_INT16, 1000_INT16]
  CALL OK(fnv_1a_hash(key16) .EQ. &
          fnv_1a_hash(TRANSFER(key16, [0_INT8])), &
          "fnv_1a_hash: INT16 key and its bytes")

  key32 = [1_INT32, -2_INT32, 1000000_INT32]
  CALL OK(fnv_1a_hash(key32) .EQ. &
          fnv_1a_hash(TRANSFER(key32, [0_INT8])), &
          "fnv_1a_hash: INT32 key and its bytes")

  key64 = [1_INT64, -2_INT64]
  CALL OK(fnv_1a_hash(key64) .EQ. &
          fnv_1a_hash(TRANSFER(key64, [0_INT8])), &
          "fnv_1a_hash: INT64 key and its bytes")
END BLOCK

! Test 5: FNV-1 and FNV-1a differ only in the order of the steps
BLOCK
  CALL OK(fnv_1a_hash("a") .NE. fnv_1_hash("a"), &
          "fnv_1a_hash: differs from fnv_1_hash")
  CALL OK(fnv_1a_hash([0_INT8]) .EQ. fnv_1_hash([0_INT8]), &
          "fnv_1a_hash: equal to fnv_1_hash for a zero byte")
END BLOCK

! Test 6: the order of the entries matters
BLOCK
  CALL OK(fnv_1a_hash([1_I4B, 2_I4B]) .NE. fnv_1a_hash([2_I4B, 1_I4B]), &
          "fnv_1a_hash: order of the entries matters")
END BLOCK

CONTAINS

!> signed 32 bit integer with the same bits as the unsigned value
PURE FUNCTION Hash32(val) RESULT(ans)
  INTEGER(INT64), INTENT(IN) :: val
  INTEGER(INT32) :: ans
  IF (val .GT. INT(HUGE(ans), INT64)) THEN
    ans = INT(val - 2_INT64**32, INT32)
  ELSE
    ans = INT(val, INT32)
  END IF
END FUNCTION Hash32

END PROGRAM main
