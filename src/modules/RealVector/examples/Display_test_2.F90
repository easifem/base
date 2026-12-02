!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing Display of an empty RealVector_
!
! An empty RealVector_ (unallocated `val`) should show its message and
! size 0, and no values. A vector of RealVector_ may hold empty items.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealVector_Method, ONLY: Display
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: an empty RealVector_ shows its message and size 0
BLOCK
  TYPE(RealVector_) :: obj
  INTEGER(I4B) :: unitNo
  OPEN (newunit=unitNo, status="scratch", action="readwrite")
  CALL Display(obj, "empty", unitNo=unitNo)
  CALL OK(HasText(unitNo, "empty"), "Display1: empty, shows msg")
  CALL OK(HasText(unitNo, "size: 0"), "Display1: empty, shows size 0")
  CLOSE (unitNo)
END BLOCK

! Test 2: a vector of RealVector_ with an empty item
BLOCK
  TYPE(RealVector_) :: obj(2)
  INTEGER(I4B) :: unitNo
  obj(1)%val = [1.25_DFP]
  OPEN (newunit=unitNo, status="scratch", action="readwrite")
  CALL Display(obj, "vec", unitNo=unitNo)
  CALL OK(HasText(unitNo, "1.25"), "Display2: empty item, shows obj(1)")
  CALL OK(HasText(unitNo, "size: 0"), "Display2: empty item, size 0")
  CLOSE (unitNo)
END BLOCK

CONTAINS

!> Returns true if any line of the file on unitNo contains txt
FUNCTION HasText(unitNo, txt) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: unitNo
  !! unit of an open scratch file
  CHARACTER(*), INTENT(IN) :: txt
  !! text to look for
  LOGICAL :: ans
  !! true if txt is found
  CHARACTER(256) :: line, iomsg
  INTEGER(I4B) :: ios

  ans = .FALSE.
  REWIND (unitNo)
  readLoop: DO
    READ (unitNo, "(A)", iostat=ios, iomsg=iomsg) line
    IF (ios .NE. 0) EXIT readLoop
    IF (INDEX(line, txt) .GT. 0) THEN
      ans = .TRUE.
      EXIT readLoop
    END IF
  END DO readLoop
END FUNCTION HasText

END PROGRAM main
