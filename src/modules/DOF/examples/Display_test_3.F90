!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Testing Display of a RealVector_ with DOF_ info (dof_Display3)
!
! Display writes to a scratch file. The test reads the file back and
! looks for the expected text. The DOF_ object has one scalar variable
! `T` with 3 nodes.

PROGRAM main
USE BaseType, ONLY: DOF_
USE BaseType, ONLY: RealVector_
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: Display
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: FMT_DOF
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(DOF_) :: obj

CALL Initiate(obj, tNodes=[3], names=["T"], spacecompo=[-1], &
              timecompo=[1], storageFMT=FMT_DOF)

! Test 1: an allocated RealVector_ shows its values
BLOCK
  TYPE(RealVector_) :: vec
  INTEGER(I4B) :: unitNo
  vec%val = [444.0_DFP, 555.0_DFP, 666.0_DFP]
  OPEN (newunit=unitNo, status="scratch", action="readwrite")
  CALL Display(vec, obj, "my vec", unitNo=unitNo)
  CALL OK(HasText(unitNo, "my vec"), "Display3: shows msg")
  CALL OK(HasText(unitNo, "DOF-1"), "Display3: shows DOF-1")
  CALL OK(HasText(unitNo, "444"), "Display3: shows 444")
  CALL OK(HasText(unitNo, "666"), "Display3: shows 666")
  CLOSE (unitNo)
END BLOCK

! Test 2: an unallocated RealVector_ still shows the message
! and the allocation status
BLOCK
  TYPE(RealVector_) :: vec
  INTEGER(I4B) :: unitNo
  OPEN (newunit=unitNo, status="scratch", action="readwrite")
  CALL Display(vec, obj, "empty vec", unitNo=unitNo)
  CALL OK(HasText(unitNo, "empty vec"), "Display3: empty, shows msg")
  CALL OK(HasText(unitNo, "vec%val allocated"), &
          "Display3: empty, shows allocation status")
  CALL OK(.NOT. HasText(unitNo, "DOF-1"), "Display3: empty, no values")
  CLOSE (unitNo)
END BLOCK

CALL DEALLOCATE (obj)

CONTAINS

!> Returns true if any line of the file on unitNo contains txt
FUNCTION HasText(unitNo, txt) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: unitNo
  !! unit of an open scratch file
  CHARACTER(*), INTENT(IN) :: txt
  !! text to look for
  LOGICAL :: ans
  !! true if txt is found
  CHARACTER(512) :: line, iomsg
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
