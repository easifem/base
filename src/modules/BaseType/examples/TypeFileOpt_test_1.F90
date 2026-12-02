!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing the constants of TypeFileOpt
!
! The constants are used in OPEN, INQUIRE and CLOSE statements.

PROGRAM main
USE BaseType, ONLY: opt => TypeFileOpt
USE GlobalData, ONLY: CHAR_LF
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: a scratch file is opened with the constants
BLOCK
  INTEGER(I4B) :: iunit, ios
  CHARACTER(256) :: iomsg
  CHARACTER(20) :: accessName, formName
  OPEN (newunit=iunit, status=opt%scratch, access=opt%sequential, &
        form=opt%formatted, action=opt%readwrite, position=opt%append, &
        iostat=ios, iomsg=iomsg)
  CALL OK(ios .EQ. 0, "OPEN, formatted scratch file")
  INQUIRE (unit=iunit, access=accessName, form=formName)
  CALL OK(TRIM(accessName) .EQ. opt%sequential, "sequential")
  CALL OK(TRIM(formName) .EQ. opt%formatted, "formatted")
  CLOSE (iunit, status=opt%delete, iostat=ios, iomsg=iomsg)
  CALL OK(ios .EQ. 0, "CLOSE, delete")
END BLOCK

! Test 2: a binary stream is opened with the constants
BLOCK
  INTEGER(I4B) :: iunit, ios
  CHARACTER(256) :: iomsg
  CHARACTER(20) :: accessName, formName
  OPEN (newunit=iunit, status=opt%scratch, access=opt%stream, &
        form=opt%unformatted, action=opt%readwrite, iostat=ios, &
        iomsg=iomsg)
  CALL OK(ios .EQ. 0, "OPEN, unformatted stream")
  INQUIRE (unit=iunit, access=accessName, form=formName)
  CALL OK(TRIM(accessName) .EQ. opt%stream, "stream")
  CALL OK(TRIM(formName) .EQ. opt%unformatted, "unformatted")
  CLOSE (iunit)
END BLOCK

! Test 3: characters
BLOCK
  CALL OK(opt%lf .EQ. CHAR_LF, "lf is a line feed")
  CALL OK(opt%comma .EQ. ",", "comma")
  CALL OK(opt%hash .EQ. "#", "hash")
  CALL OK(opt%space .EQ. " ", "space")
END BLOCK

! Test 4: newline contains a line feed
BLOCK
  CALL OK(INDEX(opt%newline, CHAR_LF) .GT. 0, &
          "newline contains a line feed")
END BLOCK

END PROGRAM main
