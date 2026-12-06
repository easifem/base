!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing Display of IntVector_ with entries beyond tsize
!
! Display shows only the active entries `val(1:tsize)`, for one vector
! and for each item of a vector of IntVector_.

PROGRAM main
USE BaseType, ONLY: IntVector_
USE GlobalData, ONLY: I4B
USE IntVector_Method, ONLY: ASSIGNMENT(=)
USE IntVector_Method, ONLY: Display
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(IntVector_) :: obj, vec(2)
INTEGER(I4B) :: unitNo

obj = [111_I4B, 222_I4B, 999_I4B]
obj%tsize = 2
vec(1) = [333_I4B, 888_I4B]
vec(1)%tsize = 1
vec(2) = [444_I4B, 777_I4B]
vec(2)%tsize = 1

! Test 1: one vector, spare entry is hidden
OPEN (newunit=unitNo, status="scratch", action="readwrite")
CALL Display(obj, "obj", unitNo=unitNo)
CALL OK(HasText(unitNo, "111"), "Display: shows 111")
CALL OK(.NOT. HasText(unitNo, "999"), "Display: hides 999")
CLOSE (unitNo)

! Test 2: vector of IntVector_, spare entries are hidden
OPEN (newunit=unitNo, status="scratch", action="readwrite")
CALL Display(vec, "vec", unitNo=unitNo)
CALL OK(HasText(unitNo, "333"), "Display: vector, shows 333")
CALL OK(HasText(unitNo, "444"), "Display: vector, shows 444")
CALL OK(.NOT. HasText(unitNo, "888"), "Display: vector, hides 888")
CALL OK(.NOT. HasText(unitNo, "777"), "Display: vector, hides 777")
CLOSE (unitNo)

CONTAINS

!> Returns true if any line of the file on iunit contains txt
FUNCTION HasText(iunit, txt) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: iunit
  !! unit of an open scratch file
  !! (named iunit to avoid masking unitNo of the main program)
  CHARACTER(*), INTENT(IN) :: txt
  !! text to look for
  LOGICAL :: ans
  !! true if txt is found
  CHARACTER(256) :: line, iomsg
  INTEGER(I4B) :: ios

  ans = .FALSE.
  REWIND (iunit)
  readLoop: DO
    READ (iunit,"(A)", iostat=ios, iomsg=iomsg) line
    IF (ios .NE. 0) EXIT readLoop
    IF (INDEX(line, txt) .GT. 0) THEN
      ans = .TRUE.
      EXIT readLoop
    END IF
  END DO readLoop
END FUNCTION HasText

END PROGRAM main
