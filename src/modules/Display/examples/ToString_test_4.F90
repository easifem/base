!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: SetToStringSettings keeps the case of the separator

PROGRAM main
USE Display_Method, ONLY: ToString
USE DisplayValue_Method, ONLY: SetToStringSettings
USE DisplayValue_Method, ONLY: ResetToStringSettings
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: vec(2)

vec = [1, 2]

! Test 1: a lower case separator stays lower case
CALL SetToStringSettings(sep=" and ")
CALL OK(ToString(vec) .EQ. "1 and 2", "lower case separator")

! Test 2: a mixed case separator keeps its case
CALL SetToStringSettings(sep=" Or ")
CALL OK(ToString(vec) .EQ. "1 Or 2", "mixed case separator")

CALL ResetToStringSettings()

END PROGRAM main
