!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing nmhash32 with exact values and with all key types
!
! For short zero keys there is a seed that cancels the internal state.
! The hash is then exactly zero. `MinusU32` builds these seeds.

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT16
USE GlobalData, ONLY: INT32
USE GlobalData, ONLY: INT64
USE GlobalData, ONLY: INT8
USE Hashing32, ONLY: nmhash32
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Constants of the algorithm
INTEGER(INT64), PARAMETER :: p2 = INT(z'85EBCA77', INT64)
INTEGER(INT64), PARAMETER :: p3 = INT(z'C2B2AE3D', INT64)
INTEGER(INT64), PARAMETER :: p4 = INT(z'27D4EB2F', INT64)
INTEGER(INT64), PARAMETER :: b24 = 2_INT64**24

INTEGER(INT8) :: zeros(8)
INTEGER(INT8) :: empty(0)

zeros = 0_INT8

! Test 1: keys of 0 to 4 bytes with a zero hash
BLOCK
  CALL OK(nmhash32(empty, MinusU32(p2)) .EQ. 0, &
          "nmhash32: zero hash, 0 bytes")
  CALL OK(nmhash32(zeros(1:1), MinusU32(p2 + b24 + 2)) .EQ. 0, &
          "nmhash32: zero hash, 1 byte")
  CALL OK(nmhash32(zeros(1:2), MinusU32(p2 + 2 * b24 + 4)) .EQ. 0, &
          "nmhash32: zero hash, 2 bytes")
  CALL OK(nmhash32(zeros(1:3), MinusU32(p2 + 3 * b24 + 6)) .EQ. 0, &
          "nmhash32: zero hash, 3 bytes")
  CALL OK(nmhash32(zeros(1:4), MinusU32(p3)) .EQ. 0, &
          "nmhash32: zero hash, 4 bytes")
END BLOCK

! Test 2: keys of 5 to 8 bytes with a zero hash
BLOCK
  INTEGER(I4B) :: ii
  LOGICAL :: isok
  isok = .TRUE.
  DO ii = 5, 8
    isok = isok .AND. (nmhash32(zeros(1:ii), MinusU32(p4 + 2)) .EQ. 0)
  END DO
  CALL OK(isok, "nmhash32: zero hash, 5 to 8 bytes")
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
  CALL OK(nmhash32(key, seed) .EQ. &
          nmhash32(TRANSFER(key, [0_INT8]), seed), &
          "nmhash32: I4B key and its bytes")

  key16 = [1_INT16, -2_INT16, 3_INT16, 400_INT16, 5_INT16]
  CALL OK(nmhash32(key16, seed) .EQ. &
          nmhash32(TRANSFER(key16, [0_INT8]), seed), &
          "nmhash32: INT16 key and its bytes")

  key64 = -7_INT64
  CALL OK(nmhash32(key64, seed) .EQ. &
          nmhash32(TRANSFER(key64, [0_INT8]), seed), &
          "nmhash32: INT64 key and its bytes, long key")

  key8 = INT([102, 111, 111, 98, 97, 114], INT8)
  CALL OK(nmhash32("foobar", seed) .EQ. nmhash32(key8, seed), &
          "nmhash32: character key and its bytes")
  CALL OK(nmhash32("", seed) .EQ. nmhash32(empty, seed), &
          "nmhash32: empty string and empty key")
END BLOCK

! Test 4: the same key and seed give the same hash, a new seed does not
BLOCK
  CALL OK(nmhash32("easifem", 1_INT32) .EQ. &
          nmhash32("easifem", 1_INT32), "nmhash32: repeatable")
  CALL OK(nmhash32("easifem", 1_INT32) .NE. &
          nmhash32("easifem", 2_INT32), "nmhash32: seed matters")
END BLOCK

! Test 5: each byte of the key changes the hash.
! The lengths cover each branch of the algorithm and its limits.
BLOCK
  INTEGER(I4B), PARAMETER :: lens(13) = [1, 2, 3, 4, 5, 8, 9, 32, 33, &
                                         255, 256, 257, 600]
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
    h0 = nmhash32(key(1:n), 7_INT32)
    DO ii = 1, n
      key(ii) = NOT(key(ii))
      isok = isok .AND. (nmhash32(key(1:n), 7_INT32) .NE. h0)
      key(ii) = NOT(key(ii))
    END DO
  END DO
  CALL OK(isok, "nmhash32: each byte changes the hash")
END BLOCK

! Test 6: a strided key gives the hash of the packed key
BLOCK
  INTEGER(I4B) :: key(20)
  INTEGER(I4B) :: ii
  key = [(ii, ii=1, 20)]
  CALL OK(nmhash32(key(1:20:2), 3_INT32) .EQ. &
          nmhash32([(ii, ii=1, 19, 2)], 3_INT32), &
          "nmhash32: strided key")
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
