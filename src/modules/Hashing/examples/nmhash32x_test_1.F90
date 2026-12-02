!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing nmhash32x with exact values and with all key types
!
! For short zero keys there is a seed that cancels the internal state.
! The hash is then exactly zero. `MinusU32` builds these seeds.

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT16
USE GlobalData, ONLY: INT32
USE GlobalData, ONLY: INT64
USE GlobalData, ONLY: INT8
USE Hashing32, ONLY: little_endian
USE Hashing32, ONLY: nmhash32
USE Hashing32, ONLY: nmhash32x
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Constants of the algorithm
INTEGER(INT64), PARAMETER :: p1 = INT(z'9E3779B1', INT64)
INTEGER(INT64), PARAMETER :: p2 = INT(z'85EBCA77', INT64)
INTEGER(INT64), PARAMETER :: p3 = INT(z'C2B2AE3D', INT64)
INTEGER(INT64), PARAMETER :: b24 = 2_INT64**24

INTEGER(INT8) :: zeros(8)
INTEGER(INT8) :: empty(0)

zeros = 0_INT8

! Test 1: keys of 0 to 4 bytes with a zero hash
BLOCK
  CALL OK(nmhash32x(empty, MinusU32(p2)) .EQ. 0, &
          "nmhash32x: zero hash, 0 bytes")
  CALL OK(nmhash32x(zeros(1:1), MinusU32(p2 + b24 + 2)) .EQ. 0, &
          "nmhash32x: zero hash, 1 byte")
  CALL OK(nmhash32x(zeros(1:2), MinusU32(p2 + 2 * b24 + 4)) .EQ. 0, &
          "nmhash32x: zero hash, 2 bytes")
  CALL OK(nmhash32x(zeros(1:3), MinusU32(p2 + 3 * b24 + 6)) .EQ. 0, &
          "nmhash32x: zero hash, 3 bytes")
  CALL OK(nmhash32x(zeros(1:4), MinusU32(p1)) .EQ. 0, &
          "nmhash32x: zero hash, 4 bytes")
END BLOCK

! Test 2: an 8 byte key with a zero hash.
! The first word cancels `p3`, the last word and the seed are zero.
BLOCK
  INTEGER(INT32) :: key(2)
  key = [MinusU32(-p3), 0_INT32]
  IF (little_endian) THEN
    CALL OK(nmhash32x(key, 0_INT32) .EQ. 0, &
            "nmhash32x: zero hash, 8 bytes")
  END IF
END BLOCK

! Test 3: all other key types hash the bytes of the key
BLOCK
  INTEGER(I4B) :: key(3)
  INTEGER(INT16) :: key16(5)
  INTEGER(INT64) :: key64(40)
  INTEGER(INT8) :: key8(6)
  INTEGER(INT32) :: seed

  seed = 12345_INT32
  key = [1_I4B, -2_I4B, 1000000_I4B]
  CALL OK(nmhash32x(key, seed) .EQ. &
          nmhash32x(TRANSFER(key, [0_INT8]), seed), &
          "nmhash32x: I4B key and its bytes")

  key16 = [1_INT16, -2_INT16, 3_INT16, 400_INT16, 5_INT16]
  CALL OK(nmhash32x(key16, seed) .EQ. &
          nmhash32x(TRANSFER(key16, [0_INT8]), seed), &
          "nmhash32x: INT16 key and its bytes")

  key64 = -7_INT64
  CALL OK(nmhash32x(key64, seed) .EQ. &
          nmhash32x(TRANSFER(key64, [0_INT8]), seed), &
          "nmhash32x: INT64 key and its bytes, long key")

  key8 = INT([102, 111, 111, 98, 97, 114], INT8)
  CALL OK(nmhash32x("foobar", seed) .EQ. nmhash32x(key8, seed), &
          "nmhash32x: character key and its bytes")
  CALL OK(nmhash32x("", seed) .EQ. nmhash32x(empty, seed), &
          "nmhash32x: empty string and empty key")
END BLOCK

! Test 4: the seed matters, and nmhash32x is not nmhash32
BLOCK
  CALL OK(nmhash32x("easifem", 1_INT32) .EQ. &
          nmhash32x("easifem", 1_INT32), "nmhash32x: repeatable")
  CALL OK(nmhash32x("easifem", 1_INT32) .NE. &
          nmhash32x("easifem", 2_INT32), "nmhash32x: seed matters")
  CALL OK(nmhash32x("easifem", 1_INT32) .NE. &
          nmhash32("easifem", 1_INT32), &
          "nmhash32x: differs from nmhash32")
END BLOCK

! Test 5: each byte of the key changes the hash.
! The lengths cover each branch of the algorithm and its limits.
BLOCK
  INTEGER(I4B), PARAMETER :: lens(17) = [1, 2, 3, 4, 5, 8, 9, 13, 16, &
                                         17, 21, 25, 32, 255, 256, &
                                         257, 600]
  INTEGER(INT8) :: key(600)
  INTEGER(INT32) :: h0
  INTEGER(I4B) :: ii, jj, n
  LOGICAL :: isok

  DO ii = 1, SIZE(key)
    key(ii) = INT(MOD(ii, 100), INT8)
  END DO

  isok = .TRUE.
  DO jj = 1, SIZE(lens)
    n = lens(jj)
    h0 = nmhash32x(key(1:n), 7_INT32)
    DO ii = 1, n
      key(ii) = NOT(key(ii))
      isok = isok .AND. (nmhash32x(key(1:n), 7_INT32) .NE. h0)
      key(ii) = NOT(key(ii))
    END DO
  END DO
  CALL OK(isok, "nmhash32x: each byte changes the hash")
END BLOCK

CONTAINS

!> signed 32 bit integer with the bits of -val modulo 2**32
PURE FUNCTION MinusU32(val) RESULT(ans)
  INTEGER(INT64), INTENT(IN) :: val
  INTEGER(INT32) :: ans
  INTEGER(INT64) :: temp
  temp = MODULO(-val, 2_INT64**32)
  IF (temp .GT. INT(HUGE(ans), INT64)) temp = temp - 2_INT64**32
  ans = INT(temp, INT32)
END FUNCTION MinusU32

END PROGRAM main
