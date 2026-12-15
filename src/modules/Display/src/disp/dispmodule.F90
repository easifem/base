! DISPMODULE, A FORTRAN 95 MODULE FOR PRETTY-PRINTING MATRICES.
! Version number 1.02 6-Sept-2008
!
! NOTE: THE MAIN MODULE, DISPMODULE, IS LATER IN THIS FILE.
!
! The usage documentation for DISPMODULE is in a separate document, that exists
! in several formats:
!
!   dispmodule_userman.doc   Word 2003 doc file
!   dispmodule_userman.pdf   PDF file
!   dispmodule_userman.html  HTML file
!   dispmodule_userman.txt   Text file
!
! Copyright (c) 2008, Kristj�n J�nasson, Dept. of Computer Science, University of
! Iceland (jonasson@hi.is). This software is free. For details see the file README.
!
! NOTE 1: STYLES
!   Styles can be LEFT, ABOVE, PAD, UNDERLINE or NUMBER. Padding is by default done with hyphen
!   characters (e.g. ---title---), but can be changed for example to asterisks with style='*PAD'.
!   Underlining is also with hypens and can also be changed, e.g. with style='*UNDERLINE'. Lower
!   or mixed case is acceptable: style='above' or style='Above'. It is also possible to specify
!   both NUMBER and one of the other styles, with e.g. style='ABOVE & NUMBER'.
!
! NOTE 2: DOUBLE PRECISION
!   The double precision functions and subroutines above (the sections marked DOUBLE PRECISION
!   PROECDURES and DOUBLE PRECISION COMPLEX PROECEDURES) are copies of the sections marked SINGLE
!   PRECISION PROCEDURES and SINGLE PRECISION COMPLEX PROCEDURES, with the kind parameter sngl
!   changed to dble, the procedure name suffixes _sngl and _cplx changed to _dble and _cpld, and
!   single changed to double (only appears in comments). The add-on module DISP_R16MOD is another
!   copy of these procedures (for quad precision).

MODULE DISPMODULE
USE DISP_CHARMOD
USE DISP_I1MOD
USE DISP_I2MOD
USE DISP_I4MOD
USE DISP_I8MOD
USE DISP_L1MOD
USE DISP_R16MOD
USE DISP_R4MOD
USE DISP_R8MOD
USE DISPCOLORMODULE, ONLY: DISPCOLOR_ELLIPSIS
USE DISPCOLORMODULE, ONLY: DISPCOLOR_RULE
USE DISPCOLORMODULE, ONLY: DisplayColorStyle_
USE DISPCOLORMODULE, ONLY: DISPCOLOR_TITLE
USE DISPMODULE_UTIL
USE GlobalData, ONLY: I4B, LGT, REAL32, REAL64
IMPLICIT NONE
PRIVATE
PUBLIC DisplayValue
  !! Main routine of package, "pretty-prints" vectors and matrices
PUBLIC SetDisplaySettings
  !! Subroutine to change default settings for DisplayValue
PUBLIC GetDisplaySettings
  !! Obtain current default settings
PUBLIC ResetDisplaySettings
  !! Call (without parameters) to restore original default settings
PUBLIC ToString
  !! Convert numbers to strings
PUBLIC SetToStringSettings
  !! Change settings for ToString
PUBLIC ResetToStringSettings
  !! Restore original default settings for ToString
PUBLIC SetNextCut
  !! Cut the next matrix with a row and a column of dots
PUBLIC SetNextStyle
  !! Writes the next item in a given color style
PUBLIC SetNextCard
  !! Writes the next item as a card
PUBLIC IsItemWaiting
  !! True if an item waits on a unit for the next item
PUBLIC DisplayColorStyle_
  !! Derived type with a color style
PUBLIC DISPCOLOR_TITLE, DISPCOLOR_RULE, DISPCOLOR_ELLIPSIS
  !! Color styles of titles, title rules and hidden entries
PUBLIC DisplaySettings_
  !! Derived type with settings
PUBLIC ASTERISK_UNIT
  !! Constant to specify displaying on asterisk unit (normally the screen)
PUBLIC PUTSTR_UNIT
  !! Constant to specify the use of subroutines putstr and putnl to display
PUBLIC NULL_UNIT
  !! Constant to specify discarding of all displayed output

INTERFACE SetNextCut
  MODULE PROCEDURE SetNextCut
END INTERFACE

INTERFACE SetNextCard
  MODULE PROCEDURE SetNextCard
END INTERFACE

INTERFACE IsItemWaiting
  MODULE PROCEDURE IsItemWaiting
END INTERFACE

INTERFACE SetNextStyle
  MODULE PROCEDURE SetNextStyle
END INTERFACE

INTERFACE SetDisplaySettings
  MODULE PROCEDURE obj_SetDisplaySettings1, obj_SetDisplaySettings2
END INTERFACE

INTEGER, PARAMETER :: ASTERISK_UNIT = -3
  !! ASTERIC FILE
INTEGER, PARAMETER :: PUTSTR_UNIT = -2
  !!
INTEGER, PARAMETER :: NULL_UNIT = -1
  !!
INTEGER, PARAMETER :: dint = I4B !kind(0)
  !! default integer
INTEGER, PARAMETER :: sngl = REAL32 !kind(0.0)
  !! single precision (default real)
INTEGER, PARAMETER :: dble = REAL64 !kind(0d0)
  !! double precision
INTEGER, PARAMETER :: dlog = LGT !kind(.false.)
  !! default logical

CONTAINS

!----------------------------------------------------------------------------
!                                                    obj_SetDisplaySettings1
!----------------------------------------------------------------------------

! Changes the display settings given as arguments.
! Absent arguments keep their value.
! Illegal values are reported and replaced by a default.

SUBROUTINE obj_SetDisplaySettings1(advance, digmax, matsep, orient, sep, &
                                   style, unit, zeroas, color, layout, shape)
  CHARACTER(*), OPTIONAL, INTENT(in) :: advance, sep, matsep, orient, &
                                        style, zeroas
  INTEGER, OPTIONAL, INTENT(in) :: digmax, unit
  CHARACTER(*), OPTIONAL, INTENT(in) :: color
  CHARACTER(*), OPTIONAL, INTENT(in) :: layout, shape
  IF (PRESENT(advance)) DEFSET%advance = upper(advance)
  IF (PRESENT(sep)) DEFSET%sep = sep
  IF (PRESENT(sep)) DEFSET%seplen = MIN(9, LEN(sep))
  IF (PRESENT(zeroas)) DEFSET%zeroas = zeroas
  IF (PRESENT(zeroas)) DEFSET%zaslen = MIN(9, LEN(zeroas))
  IF (PRESENT(matsep)) DEFSET%matsep = matsep
  IF (PRESENT(matsep)) DEFSET%matseplen = MIN(9, LEN(matsep))
  IF (PRESENT(orient)) DEFSET%orient = upper(orient)
  IF (PRESENT(style)) DEFSET%style = style
  IF (PRESENT(digmax)) DEFSET%digmax = digmax
  IF (PRESENT(unit)) DEFSET%unit = unit
  IF (PRESENT(color)) DEFSET%color = upper(color)
  IF (PRESENT(layout)) DEFSET%layout = upper(layout)
  IF (PRESENT(shape)) DEFSET%shape = upper(shape)
  CALL check_settings
END SUBROUTINE obj_SetDisplaySettings1

!----------------------------------------------------------------------------
!                                                       ResetDisplaySettings
!----------------------------------------------------------------------------

! Sets the display settings back to the factory settings.

SUBROUTINE ResetDisplaySettings()
  DEFSET = FACTORY_SETTINGS
END SUBROUTINE ResetDisplaySettings

!----------------------------------------------------------------------------
!                                                    avoid_compiler_warnings
!----------------------------------------------------------------------------

! Does nothing useful.
! It uses some pointer types so that compilers do not warn that
! they are unused.

SUBROUTINE avoid_compiler_warnings
  TYPE(boxlist), POINTER :: boxl_dummy1 => NULL(), boxl_dummy2 => NULL()
  TYPE(boxnode), POINTER :: boxn_dummy1 => NULL(), boxn_dummy2 => NULL()
  TYPE(tostring_settings), POINTER :: ts1 => NULL(), ts2 => NULL()
  ts1 => ts2
  ts2 => ts1
  boxl_dummy2 => boxl_dummy1
  boxl_dummy1 => boxl_dummy2
  boxn_dummy2 => boxn_dummy1
  boxn_dummy1 => boxn_dummy2
END SUBROUTINE avoid_compiler_warnings

!----------------------------------------------------------------------------
!                                                        SetToStringSettings
!----------------------------------------------------------------------------

! Changes the settings of `ToString` given as arguments.
! Absent arguments keep their value.
! Illegal values are reported and replaced by the factory value.

SUBROUTINE SetToStringSettings(sep, rfmt, ifmt, trimb, trimz)
  CHARACTER(*), OPTIONAL, INTENT(in) :: sep, rfmt, ifmt, trimb, trimz
  IF (PRESENT(sep)) tosset0%sep = sep
  IF (PRESENT(sep)) tosset0%seplen = MIN(9, LEN(sep))
  IF (PRESENT(rfmt)) tosset0%rfmt = upper(rfmt)
  IF (PRESENT(ifmt)) tosset0%ifmt = upper(ifmt)
  IF (PRESENT(trimb)) tosset0%trimb = upper(trimb)
  IF (PRESENT(trimz)) tosset0%trimz = upper(trimz)
  CALL tostring_check_settings
END SUBROUTINE SetToStringSettings

!----------------------------------------------------------------------------
!                                                      ResetToStringSettings
!----------------------------------------------------------------------------

! Sets the settings of `ToString` back to the factory settings.

SUBROUTINE ResetToStringSettings()
  LOGICAL dummy
  dummy = .FALSE.
  IF (dummy) CALL avoid_compiler_warnings
  tosset0 = tosfac
END SUBROUTINE ResetToStringSettings

!----------------------------------------------------------------------------
!                                                    obj_SetDisplaySettings2
!----------------------------------------------------------------------------

! Sets the display settings to `settings`, as returned by
! `GetDisplaySettings`.
! Illegal values are reported and replaced by a default.

SUBROUTINE obj_SetDisplaySettings2(settings)
  TYPE(DisplaySettings_), INTENT(in) :: settings
  DEFSET = settings
  CALL check_settings
END SUBROUTINE obj_SetDisplaySettings2

!----------------------------------------------------------------------------
!                                                         GetDisplaySettings
!----------------------------------------------------------------------------

! Returns the current display settings.

FUNCTION GetDisplaySettings() RESULT(defs)
  TYPE(DisplaySettings_) :: defs
  defs = DEFSET
END FUNCTION GetDisplaySettings

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE DISPMODULE
