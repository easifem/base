!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: StringToUID of short strings, no collisions (issue 805)

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HashingUtility, ONLY: StringToUID
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: strings that collided when the base was 53
CALL OK(StringToUID("AB") .NE. StringToUID("vA"), "AB /= vA")
CALL OK(StringToUID("A") .NE. StringToUID("A@"), "A /= A@")
CALL OK(StringToUID("@") .NE. StringToUID(""), "@ /= empty")

! Test 2: all strings of one or two printable characters have different
! values. The second character is not blank, unless the string has only
! one character.
BLOCK
  ! largest value of a string of two characters, 256 + 256 * 257
  INTEGER(I4B), PARAMETER :: n = 66048_I4B
  LOGICAL(LGT) :: isUsed(0:n), inRange, isUnique
  INTEGER(I4B) :: ii, jj, uid

  isUsed = .FALSE.
  inRange = .TRUE.
  isUnique = .TRUE.

  ! two blanks (ii = jj = 32) are the empty string
  DO ii = 32, 126
    DO jj = 32, 126
      uid = StringToUID(ACHAR(ii)//ACHAR(jj))

      IF (uid .LT. 0 .OR. uid .GT. n) THEN
        inRange = .FALSE.
      ELSE
        IF (isUsed(uid)) isUnique = .FALSE.
        isUsed(uid) = .TRUE.
      END IF
    END DO
  END DO

  CALL OK(inRange, "0 <= uid <= 66048")
  CALL OK(isUnique, "strings of at most two characters are unique")
END BLOCK

END PROGRAM main
