!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Print a reference element or topology with Display
!
! Description:
!   Display writes a reference element or a reference topology to a
!   unit (default stdout), starting with msg. This test writes to a
!   scratch file and reads the lines back.

PROGRAM main
USE BaseType, ONLY: ReferenceTopology_
USE BaseType, ONLY: ReferenceTriangle_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Line2
USE ReferenceElement_Method, ONLY: Display
USE ReferenceElement_Method, ONLY: ReferenceTopology
USE ReferenceTriangle_Method, ONLY: ReferenceTriangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: reference element
BLOCK
  TYPE(ReferenceTriangle_) :: obj
  INTEGER(I4B) :: unitno
  obj = ReferenceTriangle(nsd=2)
  OPEN (newunit=unitno, status="SCRATCH", action="READWRITE")
  CALL Display(obj, "refelem", unitno=unitno)
  CALL OK(HasText(unitno, "refelem"), "element: msg")
  CALL OK(HasText(unitno, "Triangle3"), "element: name")
  CLOSE (unitno)
END BLOCK

! Test 2: reference topology
BLOCK
  TYPE(ReferenceTopology_) :: topo
  INTEGER(I4B) :: unitno
  topo = ReferenceTopology(nptrs=[1, 2], name=Line2)
  OPEN (newunit=unitno, status="SCRATCH", action="READWRITE")
  CALL Display(topo, "topo", unitno=unitno)
  CALL OK(HasText(unitno, "Line2"), "topology: name")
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
