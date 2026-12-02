!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing Display of RealVector_ and of a vector of RealVector_
!
! Display writes to a scratch file. The test reads the file back and
! looks for the message, the size and the values.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealVector_Method, ONLY: Display
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: a RealVector_ shows its message, size and values
BLOCK
  TYPE(RealVector_) :: obj
  INTEGER(I4B) :: unitNo
  obj%val = [2.5_DFP, 7.25_DFP, 9.75_DFP]
  OPEN (newunit=unitNo, status="scratch", action="readwrite")
  CALL Display(obj, "myVec", unitNo=unitNo)
  CALL OK(HasText(unitNo, "myVec"), "Display1: shows msg")
  CALL OK(HasText(unitNo, "size: 3"), "Display1: shows size")
  CALL OK(HasText(unitNo, "2.5"), "Display1: shows 2.5")
  CALL OK(HasText(unitNo, "7.25"), "Display1: shows 7.25")
  CALL OK(HasText(unitNo, "9.75"), "Display1: shows 9.75")
  CLOSE (unitNo)
END BLOCK

! Test 2: a long RealVector_ on a file shows every entry
BLOCK
  TYPE(RealVector_) :: obj
  INTEGER(I4B) :: unitNo, ii
  obj%val = [(REAL(ii, DFP) + 0.5_DFP, ii=1, 20)]
  OPEN (newunit=unitNo, status="scratch", action="readwrite")
  CALL Display(obj, "long", unitNo=unitNo)
  CALL OK(HasText(unitNo, "size: 20"), "Display1: long, shows size")
  CALL OK(HasText(unitNo, "10.5"), "Display1: long, shows middle")
  CALL OK(HasText(unitNo, "20.5"), "Display1: long, shows last")
  CLOSE (unitNo)
END BLOCK

! Test 3: a vector of RealVector_ shows its size and every item
BLOCK
  TYPE(RealVector_) :: obj(2)
  INTEGER(I4B) :: unitNo
  obj(1)%val = [1.25_DFP]
  obj(2)%val = [3.75_DFP, 4.5_DFP]
  OPEN (newunit=unitNo, status="scratch", action="readwrite")
  CALL Display(obj, "vec", unitNo=unitNo)
  CALL OK(HasText(unitNo, "vec"), "Display2: shows msg")
  CALL OK(HasText(unitNo, "size : 2"), "Display2: shows number of items")
  CALL OK(HasText(unitNo, "(1)"), "Display2: shows label of obj(1)")
  CALL OK(HasText(unitNo, "(2)"), "Display2: shows label of obj(2)")
  CALL OK(HasText(unitNo, "1.25"), "Display2: shows obj(1)")
  CALL OK(HasText(unitNo, "3.75"), "Display2: shows obj(2) entry 1")
  CALL OK(HasText(unitNo, "4.5"), "Display2: shows obj(2) entry 2")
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
