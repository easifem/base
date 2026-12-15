!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Real2Str keeps 12 digits and the letter E of the exponent
!
! Description:
!   The format G17.7 kept only 7 digits of a double precision real. It
!   wrote 1.0E-300 as 0.1000000-299, without the letter E.

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64
USE MiscUtility, ONLY: Real2Str
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(REAL64), PARAMETER :: rtol = 1.0E-11_REAL64
REAL(REAL64), PARAMETER :: vals(4) = [1.0_REAL64 / 3.0_REAL64, &
                             -1.23456789012E-300_REAL64, &
                             9.87654321098E+300_REAL64, 123456.789012_REAL64]
CHARACTER(LEN=20) :: s
CHARACTER(LEN=256) :: msg
REAL(REAL64) :: r
INTEGER(I4B) :: ii, ios

DO ii = 1, SIZE(vals)
  s = Real2Str(vals(ii))
  READ (s, *, iostat=ios, iomsg=msg) r
  CALL OK(ios .EQ. 0, "can be read: "//TRIM(s))
  CALL OK(ABS(r - vals(ii)) .LE. rtol * ABS(vals(ii)), "12 digits: "//TRIM(s))
END DO

s = Real2Str(vals(2))
CALL OK(INDEX(s, "E-") .GT. 0, "small value has the letter E")
s = Real2Str(vals(3))
CALL OK(INDEX(s, "E+") .GT. 0, "large value has the letter E")

! single precision is not changed
s = Real2Str(1.5_REAL32)
CALL OK(TRIM(s) .EQ. "1.500000", "single precision")

END PROGRAM main
