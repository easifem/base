!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Testing Display of a DOF_ object (dof_Display1)
!
! Display writes to a scratch file. The test reads the file back and
! looks for the expected text. The DOF_ object has a vector variable
! `U` (3 space components, 10 nodes) and a scalar variable `P`
! (5 nodes).

PROGRAM main
USE BaseType, ONLY: DOF_
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: Display
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: FMT_DOF
USE GlobalData, ONLY: FMT_NODES
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: an initiated DOF_ shows the message and each variable
BLOCK
  TYPE(DOF_) :: obj
  INTEGER(I4B) :: unitNo
  CALL Initiate(obj, tNodes=[10, 5], names=["U", "P"], &
                spacecompo=[3, -1], timecompo=[1, 1], storageFMT=FMT_DOF)
  OPEN (newunit=unitNo, status="scratch", action="readwrite")
  CALL Display(obj, "my dof", unitNo=unitNo)
  CALL OK(HasText(unitNo, "my dof"), "Display1: shows msg")
  CALL OK(HasText(unitNo, "Total Physical Variables"), &
          "Display1: shows number of variables")
  CALL OK(HasText(unitNo, "Name : U"), "Display1: shows name U")
  CALL OK(HasText(unitNo, "Name : P"), "Display1: shows name P")
  CALL OK(HasText(unitNo, "Scalar"), "Display1: P is scalar")
  CALL OK(HasText(unitNo, "Storage Format : DOF"), &
          "Display1: shows FMT_DOF")
  CALL OK(HasText(unitNo, "Value map"), "Display1: shows valMap")
  CLOSE (unitNo)
  CALL DEALLOCATE (obj)
END BLOCK

! Test 2: FMT_NODES storage is shown as Nodes
BLOCK
  TYPE(DOF_) :: obj
  INTEGER(I4B) :: unitNo
  CALL Initiate(obj, tNodes=[4], names=["V"], spacecompo=[2], &
                timecompo=[1], storageFMT=FMT_NODES)
  OPEN (newunit=unitNo, status="scratch", action="readwrite")
  CALL Display(obj, "nodes dof", unitNo=unitNo)
  CALL OK(HasText(unitNo, "Storage Format : Nodes"), &
          "Display1: shows FMT_NODES")
  CALL OK(.NOT. HasText(unitNo, "Scalar"), "Display1: V is not scalar")
  CLOSE (unitNo)
  CALL DEALLOCATE (obj)
END BLOCK

! Test 3: an empty DOF_ shows the message and stops
BLOCK
  TYPE(DOF_) :: obj
  INTEGER(I4B) :: unitNo
  OPEN (newunit=unitNo, status="scratch", action="readwrite")
  CALL Display(obj, "empty dof", unitNo=unitNo)
  CALL OK(HasText(unitNo, "empty dof"), "Display1: empty, shows msg")
  CALL OK(HasText(unitNo, "obj%map allocated"), &
          "Display1: empty, shows map status")
  CALL OK(.NOT. HasText(unitNo, "Total Physical Variables"), &
          "Display1: empty, no variables")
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
