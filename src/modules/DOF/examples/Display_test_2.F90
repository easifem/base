!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Testing Display of a real vector with DOF_ info (dof_Display2)
!
! Display writes to a scratch file. The test reads the file back and
! looks for the expected text. The DOF_ object has one vector variable
! `U` with 3 space components and 4 nodes, so the vector has 12 values.
! Each degree of freedom is shown under the label `DOF-<idof>`.

PROGRAM main
USE BaseType, ONLY: DOF_
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: Display
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: FMT_DOF
USE GlobalData, ONLY: FMT_NODES
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: FMT_DOF, every degree of freedom is shown
BLOCK
  TYPE(DOF_) :: obj
  REAL(DFP), ALLOCATABLE :: vec(:)
  INTEGER(I4B) :: unitNo
  CALL Initiate(obj, tNodes=[4], names=["U"], spacecompo=[3], &
                timecompo=[1], storageFMT=FMT_DOF)
  CALL Initiate(val=vec, obj=obj)
  vec(1:4) = 111.0_DFP
  vec(5:8) = 222.0_DFP
  vec(9:12) = 333.0_DFP
  OPEN (newunit=unitNo, status="scratch", action="readwrite")
  CALL Display(vec, obj, "my vec", unitNo=unitNo)
  CALL OK(HasText(unitNo, "U"), "Display2: FMT_DOF, shows name U")
  CALL OK(HasText(unitNo, "DOF-1"), "Display2: FMT_DOF, shows DOF-1")
  CALL OK(HasText(unitNo, "DOF-3"), "Display2: FMT_DOF, shows DOF-3")
  CALL OK(HasText(unitNo, "111"), "Display2: FMT_DOF, shows 111")
  CALL OK(HasText(unitNo, "333"), "Display2: FMT_DOF, shows 333")
  CLOSE (unitNo)
  CALL DEALLOCATE (obj)
END BLOCK

! Test 2: FMT_NODES, every degree of freedom is shown
BLOCK
  TYPE(DOF_) :: obj
  REAL(DFP), ALLOCATABLE :: vec(:)
  INTEGER(I4B) :: unitNo
  CALL Initiate(obj, tNodes=[4], names=["U"], spacecompo=[3], &
                timecompo=[1], storageFMT=FMT_NODES)
  CALL Initiate(val=vec, obj=obj)
  vec(1::3) = 111.0_DFP
  vec(2::3) = 222.0_DFP
  vec(3::3) = 333.0_DFP
  OPEN (newunit=unitNo, status="scratch", action="readwrite")
  CALL Display(vec, obj, "my vec", unitNo=unitNo)
  CALL OK(HasText(unitNo, "DOF-2"), "Display2: FMT_NODES, shows DOF-2")
  CALL OK(HasText(unitNo, "222"), "Display2: FMT_NODES, shows 222")
  CLOSE (unitNo)
  CALL DEALLOCATE (obj)
END BLOCK

! Test 3: the message passed by the caller is shown
! dof_Display2 now writes 'DOF data : ' instead of msg (known bug)
BLOCK
  TYPE(DOF_) :: obj
  REAL(DFP), ALLOCATABLE :: vec(:)
  INTEGER(I4B) :: unitNo
  CALL Initiate(obj, tNodes=[2], names=["T"], spacecompo=[-1], &
                timecompo=[1], storageFMT=FMT_DOF)
  CALL Initiate(val=vec, obj=obj)
  vec = 1.0_DFP
  OPEN (newunit=unitNo, status="scratch", action="readwrite")
  CALL Display(vec, obj, "temperature field", unitNo=unitNo)
  CALL OK(HasText(unitNo, "temperature field"), "Display2: shows msg")
  CLOSE (unitNo)
  CALL DEALLOCATE (obj)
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
