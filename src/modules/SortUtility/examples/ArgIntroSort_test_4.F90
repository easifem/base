!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: ArgIntroSort of a long constant vector needs little memory
!
! Description:
!   Regression test for issue 829. With equal keys every split removes
!   one entry, so the recursion reaches its largest depth. Each level
!   used to hold two work vectors, about 100 MB in total here.
!
!   The test reads the peak memory of the process from
!   /proc/self/status. Where this file does not exist, the peak is 0
!   and the memory check always passes.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE SortUtility, ONLY: ArgIntroSort
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 500000
INTEGER(I4B), PARAMETER :: maxIncrease = 50000
!! largest increase of the peak memory that is accepted, in kB

INTEGER(I4B), ALLOCATABLE :: a(:), arg(:)
REAL(DFP), ALLOCATABLE :: r(:)
INTEGER(I4B) :: ii, peak

ALLOCATE (a(n), arg(n), r(n))

! Test 1: integer vector
a = 1
arg = [(ii, ii=1, n)]
peak = PeakMemory()
CALL ArgIntroSort(a, arg)
peak = PeakMemory() - peak
CALL OK(peak .LT. maxIncrease, "I4B: small work memory")
CALL OK(IsPermutation(arg), "I4B: arg is a permutation")

! Test 2: real vector
r = 1.0_DFP
arg = [(ii, ii=1, n)]
CALL ArgIntroSort(r, arg)
CALL OK(IsPermutation(arg), "DFP: arg is a permutation")

CONTAINS

!> Peak virtual memory of this process in kB, 0 if it is not known
FUNCTION PeakMemory() RESULT(ans)
  INTEGER(I4B) :: ans
  INTEGER(I4B) :: unitNo, ierr
  CHARACTER(256) :: line, msg

  ans = 0
  OPEN (NEWUNIT=unitNo, FILE="/proc/self/status", STATUS="OLD", &
        ACTION="READ", IOSTAT=ierr, IOMSG=msg)
  IF (ierr .NE. 0) RETURN

  readLines: DO
    READ (unitNo, "(A)", IOSTAT=ierr, IOMSG=msg) line
    IF (ierr .NE. 0) EXIT readLines
    IF (line(1:7) .EQ. "VmPeak:") THEN
      READ (line(8:), *, IOSTAT=ierr, IOMSG=msg) ans
      IF (ierr .NE. 0) ans = 0
      EXIT readLines
    END IF
  END DO readLines

  CLOSE (unitNo)
END FUNCTION PeakMemory

!> True if x contains each of 1, ..., SIZE(x) once
FUNCTION IsPermutation(x) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: x(:)
  LOGICAL :: ans
  LOGICAL, ALLOCATABLE :: found(:)

  ans = ALL(x .GE. 1) .AND. ALL(x .LE. SIZE(x))
  IF (.NOT. ans) RETURN

  ALLOCATE (found(SIZE(x)))
  found = .FALSE.
  found(x) = .TRUE.
  ans = ALL(found)
END FUNCTION IsPermutation

END PROGRAM main
