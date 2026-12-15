!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: A string assigned to a logical value

PROGRAM main
USE ApproxUtility, ONLY: ASSIGNMENT(=)
USE ApproxUtility, ONLY: CharToNumber
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

LOGICAL(LGT) :: abool

! Test 1: upper case
abool = "TRUE"
CALL OK(abool, "TRUE")
abool = "True"
CALL OK(abool, "True")

! Test 2: Fortran forms
abool = ".TRUE."
CALL OK(abool, ".TRUE.")
abool = "T"
CALL OK(abool, "T")
abool = ".t."
CALL OK(abool, ".t.")

! Test 3: blanks at both ends
CALL CharToNumber(abool, "  true ")
CALL OK(abool, "blanks at both ends")

! Test 4: any other string is false
abool = "FALSE"
CALL OK(.NOT. abool, "FALSE")
abool = "truely"
CALL OK(.NOT. abool, "truely")
abool = "true false"
CALL OK(.NOT. abool, "true false")
abool = ""
CALL OK(.NOT. abool, "empty string")

END PROGRAM main
