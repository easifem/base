!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: Input and output units of GlobalData
!
! Error messages go to `stderr`. It must be the standard error unit,
! so that `2>` can separate errors from the normal output.

PROGRAM main
USE, INTRINSIC :: ISO_FORTRAN_ENV, ONLY: ERROR_UNIT
USE, INTRINSIC :: ISO_FORTRAN_ENV, ONLY: INPUT_UNIT
USE, INTRINSIC :: ISO_FORTRAN_ENV, ONLY: OUTPUT_UNIT
USE GlobalData, ONLY: stderr
USE GlobalData, ONLY: stdin
USE GlobalData, ONLY: stdout
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: stdin and stdout are the standard units
BLOCK
  CALL OK(stdin .EQ. INPUT_UNIT, "stdin is INPUT_UNIT")
  CALL OK(stdout .EQ. OUTPUT_UNIT, "stdout is OUTPUT_UNIT")
END BLOCK

! Test 2: stderr is the standard error unit
BLOCK
  CALL OK(stderr .EQ. ERROR_UNIT, "stderr is ERROR_UNIT")
END BLOCK

END PROGRAM main
