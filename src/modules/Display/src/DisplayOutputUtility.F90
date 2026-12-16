MODULE DisplayOutputUtility ! DUMMY VERSION
! An auxilliary module that accompanies DISPMODULE. This module contains
! dummy versions of the subroutines WriteString and WriteNewLine that do
! nothing. It is needed to avoid an "undefined symbol" link error for these.
! In addition it defines the named constant (or parameter) DEFAULT_UNIT =
! -3, which makes the asterisk unit (usually the screen) the default to
! display on.
!
! The purpose of having this module is to make displaying possible in
! situations where ordinary print- and write-statements do not work. Then
! this module should be replaced by one defining functional versions of
! WriteString and WriteNewLine. An example is given by the commented out
! DisplayOutputUtility for Matlab mex files below.
!
IMPLICIT NONE
INTEGER, PARAMETER :: DEFAULT_UNIT = -3
!
CONTAINS

!----------------------------------------------------------------------------
!                                                                WriteString
!----------------------------------------------------------------------------

! Writes the string `s` on the unit -2.
! This dummy version does nothing.

SUBROUTINE WriteString(s)
  CHARACTER(*), INTENT(in) :: s
  INTEGER ldummy, ldummy1
  ! these variables exist to avoid unused variable warnings
  ldummy = LEN(s)
  ldummy1 = ldummy
  ldummy = ldummy1
END SUBROUTINE WriteString

!----------------------------------------------------------------------------
!                                                               WriteNewLine
!----------------------------------------------------------------------------

! Ends the line on the unit -2.
! This dummy version does nothing.

SUBROUTINE WriteNewLine()
END SUBROUTINE WriteNewLine
END MODULE DisplayOutputUtility
