!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: FacetElements_Pyramid is not implemented and prints an error
!
! The test connects the unit stderr to a scratch file. Then it looks for
! the name of the routine in the text.

PROGRAM main
USE BaseType, ONLY: ReferenceElement_
USE BaseType, ONLY: ReferencePyramid_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Pyramid5
USE GlobalData, ONLY: stderr
USE ReferenceElement_Method, ONLY: GetFacetElements
USE ReferencePyramid_Method, ONLY: FacetElements_Pyramid
USE ReferencePyramid_Method, ONLY: ReferencePyramid
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(ReferencePyramid_) :: refelem
TYPE(ReferenceElement_) :: ans(5)

refelem = ReferencePyramid(nsd=3_I4B)

! Test 1: facet elements from a reference element
CALL StartCapture()
CALL FacetElements_Pyramid(refelem=refelem, ans=ans)
CALL CheckError("FacetElements_Pyramid1")

! Test 2: facet elements from an element type
CALL StartCapture()
CALL FacetElements_Pyramid(elemType=Pyramid5, nsd=3_I4B, ans=ans)
CALL CheckError("FacetElements_Pyramid2")

! Test 3: facet elements through GetFacetElements
CALL StartCapture()
CALL GetFacetElements(refelem=refelem, ans=ans)
CALL CheckError("FacetElements_Pyramid1")

CONTAINS

SUBROUTINE StartCapture()
  ! from here on, text written to stderr goes to an empty scratch file;
  ! OPEN cannot make a connected unit a scratch file, so close it first
  CLOSE (unit=stderr)
  OPEN (unit=stderr, status="SCRATCH", action="READWRITE", &
        form="FORMATTED")
END SUBROUTINE StartCapture

SUBROUTINE CheckError(routine)
  CHARACTER(*), INTENT(IN) :: routine
  CHARACTER(1024) :: line
  CHARACTER(256) :: msg
  INTEGER :: ios
  LOGICAL :: isok

  isok = .FALSE.
  REWIND (unit=stderr)
  ios = 0
  DO WHILE (ios .EQ. 0)
    line = ""
    READ (unit=stderr, fmt="(A)", iostat=ios, iomsg=msg) line
    IF (ios .EQ. 0 .AND. INDEX(line, routine) .GT. 0) isok = .TRUE.
  END DO
  CLOSE (unit=stderr)

  CALL OK(isok, routine//": prints an error to stderr")
END SUBROUTINE CheckError

END PROGRAM main
