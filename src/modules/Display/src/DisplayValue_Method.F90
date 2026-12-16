! DISPMODULE, A FORTRAN 95 MODULE FOR PRETTY-PRINTING MATRICES.
! Version number 1.02 6-Sept-2008
!
! EASIFEM changed this copy: it renamed the module DISPMODULE and its
! procedures, and added colors and cards.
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
!   The procedures for double precision (DisplayReal64_Method) and quad
!   precision (DisplayReal128_Method) are copies of those for single
!   precision (DisplayReal32_Method). Only the kind parameter differs:
!   sngl, dble or quad. The procedures have the same names in each module.

MODULE DisplayValue_Method
USE DisplayBoxUtility, ONLY: BoxList_
USE DisplayBoxUtility, ONLY: BoxNode_
USE DisplayBoxUtility, ONLY: CheckDisplaySettings
USE DisplayBoxUtility, ONLY: CheckToStringSettings
USE DisplayBoxUtility, ONLY: defset
USE DisplayBoxUtility, ONLY: DisplaySettings_
USE DisplayBoxUtility, ONLY: factory_settings
USE DisplayBoxUtility, ONLY: IsItemWaiting
USE DisplayBoxUtility, ONLY: SetNextCard
USE DisplayBoxUtility, ONLY: SetNextCut
USE DisplayBoxUtility, ONLY: SetNextStyle
USE DisplayBoxUtility, ONLY: tosfac
USE DisplayBoxUtility, ONLY: tosset0
USE DisplayBoxUtility, ONLY: ToStringSettings_
USE DisplayBoxUtility, ONLY: UpperString
USE DisplayColorUtility, ONLY: DISPCOLOR_ELLIPSIS
USE DisplayColorUtility, ONLY: DISPCOLOR_RULE
USE DisplayColorUtility, ONLY: DISPCOLOR_TITLE
USE DisplayColorUtility, ONLY: DisplayColorStyle_
USE DisplayInt16_Method, ONLY: DisplayValue
USE DisplayInt16_Method, ONLY: ToString
USE DisplayInt32_Method, ONLY: DisplayValue
USE DisplayInt32_Method, ONLY: ToString
USE DisplayInt64_Method, ONLY: DisplayValue
USE DisplayInt64_Method, ONLY: ToString
USE DisplayInt8_Method, ONLY: DisplayValue
USE DisplayInt8_Method, ONLY: ToString
USE DisplayLogical_Method, ONLY: DisplayValue
USE DisplayLogical_Method, ONLY: ToString
#ifdef USE_Real128
USE DisplayReal128_Method, ONLY: DisplayValue
USE DisplayReal128_Method, ONLY: ToString
#endif
USE DisplayReal32_Method, ONLY: DisplayValue
USE DisplayReal32_Method, ONLY: ToString
USE DisplayReal64_Method, ONLY: DisplayValue
USE DisplayReal64_Method, ONLY: ToString
USE DisplayString_Method, ONLY: DisplayValue
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64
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
  !! Constant to display with the subroutines WriteString and
  !! WriteNewLine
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
  IF (PRESENT(advance)) DEFSET%advance = UpperString(advance)
  IF (PRESENT(sep)) DEFSET%sep = sep
  IF (PRESENT(sep)) DEFSET%seplen = MIN(9, LEN(sep))
  IF (PRESENT(zeroas)) DEFSET%zeroas = zeroas
  IF (PRESENT(zeroas)) DEFSET%zaslen = MIN(9, LEN(zeroas))
  IF (PRESENT(matsep)) DEFSET%matsep = matsep
  IF (PRESENT(matsep)) DEFSET%matseplen = MIN(9, LEN(matsep))
  IF (PRESENT(orient)) DEFSET%orient = UpperString(orient)
  IF (PRESENT(style)) DEFSET%style = style
  IF (PRESENT(digmax)) DEFSET%digmax = digmax
  IF (PRESENT(unit)) DEFSET%unit = unit
  IF (PRESENT(color)) DEFSET%color = UpperString(color)
  IF (PRESENT(layout)) DEFSET%layout = UpperString(layout)
  IF (PRESENT(shape)) DEFSET%shape = UpperString(shape)
  CALL CheckDisplaySettings
END SUBROUTINE obj_SetDisplaySettings1

!----------------------------------------------------------------------------
!                                                       ResetDisplaySettings
!----------------------------------------------------------------------------

! Sets the display settings back to the factory settings.

SUBROUTINE ResetDisplaySettings()
  DEFSET = FACTORY_SETTINGS
END SUBROUTINE ResetDisplaySettings

!----------------------------------------------------------------------------
!                                                      AvoidCompilerWarnings
!----------------------------------------------------------------------------

! Does nothing useful.
! It uses some pointer types so that compilers do not warn that
! they are unused.

SUBROUTINE AvoidCompilerWarnings
  TYPE(BoxList_), POINTER :: boxl_dummy1 => NULL(), boxl_dummy2 => NULL()
  TYPE(BoxNode_), POINTER :: boxn_dummy1 => NULL(), boxn_dummy2 => NULL()
  TYPE(ToStringSettings_), POINTER :: ts1 => NULL(), ts2 => NULL()
  ts1 => ts2
  ts2 => ts1
  boxl_dummy2 => boxl_dummy1
  boxl_dummy1 => boxl_dummy2
  boxn_dummy2 => boxn_dummy1
  boxn_dummy1 => boxn_dummy2
END SUBROUTINE AvoidCompilerWarnings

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
  IF (PRESENT(rfmt)) tosset0%rfmt = UpperString(rfmt)
  IF (PRESENT(ifmt)) tosset0%ifmt = UpperString(ifmt)
  IF (PRESENT(trimb)) tosset0%trimb = UpperString(trimb)
  IF (PRESENT(trimz)) tosset0%trimz = UpperString(trimz)
  CALL CheckToStringSettings
END SUBROUTINE SetToStringSettings

!----------------------------------------------------------------------------
!                                                      ResetToStringSettings
!----------------------------------------------------------------------------

! Sets the settings of `ToString` back to the factory settings.

SUBROUTINE ResetToStringSettings()
  LOGICAL dummy
  dummy = .FALSE.
  IF (dummy) CALL AvoidCompilerWarnings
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
  CALL CheckDisplaySettings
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

END MODULE DisplayValue_Method
