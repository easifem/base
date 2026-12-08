!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing water_hash with exact values and with all key types
!
! The seed of `water_hash` is a 64 bit integer. A seed of `-p5` cancels
! the internal state of a short key. The hash is then exactly zero.

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT16
USE GlobalData, ONLY: INT32
USE GlobalData, ONLY: INT64
USE GlobalData, ONLY: INT8
USE Hashing32, ONLY: water_hash
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Constants of the algorithm
INTEGER(INT64), PARAMETER :: p2 = INT(z'8EBC6AF1', INT64)
INTEGER(INT64), PARAMETER :: p3 = INT(z'589965CD', INT64)
INTEGER(INT64), PARAMETER :: p5 = INT(z'EB44ACCB', INT64)

INTEGER(INT8) :: zeros(8)
INTEGER(INT8) :: empty(0)

zeros = 0_INT8

! Test 1: an empty key
BLOCK
  INTEGER(INT64) :: val
  CALL OK(water_hash(empty, -p5) .EQ. 0, &
          "water_hash: empty key, zero hash")
  ! (1 + 2**16) * z'A0761D65' is z'A076BDDB1D65'
  val = INT(water_hash(empty, 1_INT64 - p5), INT64)
  CALL OK(MODULO(val, 2_INT64**32) .EQ. INT(z'BDDA7CEF', INT64), &
          "water_hash: empty key, known hash")
  CALL OK(water_hash("", 9_INT64) .EQ. water_hash(empty, 9_INT64), &
          "water_hash: empty string and empty key")
END BLOCK

! Test 2: keys of 1 and 2 bytes with a zero hash
BLOCK
  CALL OK(water_hash([55_INT8], p2 - p5) .EQ. 0, &
          "water_hash: zero hash, 1 byte")
  CALL OK(water_hash([5_INT8, 6_INT8], p3 - p5) .EQ. 0, &
          "water_hash: zero hash, 2 bytes")
END BLOCK

! Test 3: zero keys of 3 to 8 bytes with a zero hash
BLOCK
  INTEGER(I4B) :: ii
  LOGICAL :: isok
  isok = .TRUE.
  DO ii = 3, 8
    isok = isok .AND. (water_hash(zeros(1:ii), -p5) .EQ. 0)
  END DO
  CALL OK(isok, "water_hash: zero hash, 3 to 8 bytes")
END BLOCK

! Test 4: all other key types hash the bytes of the key
BLOCK
  INTEGER(I4B) :: key(3)
  INTEGER(INT16) :: key16(5)
  INTEGER(INT64) :: key64(5)
  INTEGER(INT8) :: key8(6)
  INTEGER(INT64) :: seed

  seed = 12345_INT64
  key = [1_I4B, -2_I4B, 1000000_I4B]
  CALL OK(water_hash(key, seed) .EQ. &
          water_hash(TRANSFER(key, [0_INT8]), seed), &
          "water_hash: I4B key and its bytes")

  key16 = [1_INT16, -2_INT16, 3_INT16, 400_INT16, 5_INT16]
  CALL OK(water_hash(key16, seed) .EQ. &
          water_hash(TRANSFER(key16, [0_INT8]), seed), &
          "water_hash: INT16 key and its bytes")

  key64 = -7_INT64
  CALL OK(water_hash(key64, seed) .EQ. &
          water_hash(TRANSFER(key64, [0_INT8]), seed), &
          "water_hash: INT64 key and its bytes")

  key8 = INT([102, 111, 111, 98, 97, 114], INT8)
  CALL OK(water_hash("foobar", seed) .EQ. water_hash(key8, seed), &
          "water_hash: character key and its bytes")
END BLOCK

! Test 5: the same key and seed give the same hash, a new seed does not
BLOCK
  CALL OK(water_hash("easifem", 1_INT64) .EQ. &
          water_hash("easifem", 1_INT64), "water_hash: repeatable")
  CALL OK(water_hash("easifem", 1_INT64) .NE. &
          water_hash("easifem", 2_INT64), "water_hash: seed matters")
END BLOCK

! Test 6: each byte of the key changes the hash.
! Lengths 1 to 33 cover each tail length and the 16 byte loop.
BLOCK
  INTEGER(INT8) :: key(33)
  INTEGER(INT32) :: h0
  INTEGER(I4B) :: ii, n
  LOGICAL :: isok

  key = [(INT(3 * ii, INT8), ii=1, SIZE(key))]

  isok = .TRUE.
  DO n = 1, SIZE(key)
    h0 = water_hash(key(1:n), 7_INT64)
    DO ii = 1, n
      key(ii) = NOT(key(ii))
      isok = isok .AND. (water_hash(key(1:n), 7_INT64) .NE. h0)
      key(ii) = NOT(key(ii))
    END DO
  END DO
  CALL OK(isok, "water_hash: each byte changes the hash")
END BLOCK

END PROGRAM main
