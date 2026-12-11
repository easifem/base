!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Display of an empty reference element and topology
!
! Description:
!   Display prints "NOT ALLOCATED" for each array of a reference
!   element or a reference topology that is not allocated. This test
!   writes to a scratch file and reads the lines back.

PROGRAM main
USE BaseType, ONLY: ReferenceElement_
USE BaseType, ONLY: ReferenceTopology_
USE GlobalData, ONLY: I4B
USE ReferenceElement_Method, ONLY: Display
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: empty reference element
BLOCK
  TYPE(ReferenceElement_) :: obj
  INTEGER(I4B) :: unitno
  OPEN (newunit=unitno, status="SCRATCH", action="READWRITE")
  CALL Display(obj, "empty", unitno=unitno)
  CALL OK(HasText(unitno, "XiJ : NOT ALLOCATED"), "element: no xiJ")
  CALL OK(HasText(unitno, "Topology : NOT ALLOCATED"), &
          "element: no topology")
  CLOSE (unitno)
END BLOCK

! Test 2: empty reference topology
BLOCK
  TYPE(ReferenceTopology_) :: topo
  INTEGER(I4B) :: unitno
  OPEN (newunit=unitno, status="SCRATCH", action="READWRITE")
  CALL Display(topo, "empty", unitno=unitno)
  CALL OK(HasText(unitno, "Nptrs: NOT ALLOCATED"), "topology: no nptrs")
  CLOSE (unitno)
END BLOCK

CONTAINS

! True if a line of the file on unitno contains text
FUNCTION HasText(unitno, text) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: unitno
  CHARACTER(*), INTENT(IN) :: text
  LOGICAL :: ans
  CHARACTER(256) :: line, msg
  INTEGER(I4B) :: ios

  ans = .FALSE.
  ios = 0
  REWIND (unitno)
  DO WHILE (ios .EQ. 0 .AND. .NOT. ans)
    READ (unitno, "(A)", iostat=ios, iomsg=msg) line
    IF (ios .EQ. 0) ans = INDEX(line, text) .GT. 0
  END DO
END FUNCTION HasText

END PROGRAM main
