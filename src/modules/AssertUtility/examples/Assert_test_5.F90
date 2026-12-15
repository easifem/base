!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing Assert with a vector of integers, all checks pass

PROGRAM main
USE AssertUtility, ONLY: Assert
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: msg = "entries of nn are not same"

! Assert stops the program in Debug mode when a check fails, so each
! OK line is reached only if the check passed.

! Test 1: all entries are equal
BLOCK
  INTEGER(I4B) :: nn(4)
  nn = [4, 4, 4, 4]
  CALL Assert(nn=nn, msg=msg, file=__FILE__, line=__LINE__, &
              routine="main()")
  CALL OK(ALL(nn .EQ. 4_I4B), "Assert(nn) equal entries")
END BLOCK

! Test 2: vector of size one
BLOCK
  CALL Assert(nn=[9_I4B], msg=msg, file=__FILE__, line=__LINE__, &
              routine="main()")
  CALL OK(.TRUE., "Assert(nn) size one")
END BLOCK

! Test 3: array section with a stride, the skipped entries differ
BLOCK
  INTEGER(I4B) :: nn(5)
  nn = [2, 7, 2, 8, 2]
  CALL Assert(nn=nn(1:5:2), msg=msg, file=__FILE__, line=__LINE__, &
              routine="main()")
  CALL OK(.TRUE., "Assert(nn) array section")
END BLOCK

! Test 4: shape of a cube
BLOCK
  REAL(DFP) :: a(3, 3, 3)
  CALL Assert(nn=SHAPE(a), msg=msg, file=__FILE__, line=__LINE__, &
              routine="main()")
  CALL OK(.TRUE., "Assert(nn) shape of a cube")
END BLOCK

END PROGRAM main
