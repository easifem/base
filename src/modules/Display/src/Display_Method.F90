! This program is a part of EASIFEM library
! Copyright (C) 2020-2021  Vikas Sharma, Ph.D
!
! This program is free software: you can redistribute it and/or modify
! it under the terms of the GNU General Public License as published by
! the Free Software Foundation, either version 3 of the License, or
! (at your option) any later version.
!
! This program is distributed in the hope that it will be useful,
! but WITHOUT ANY WARRANTY; without even the implied warranty of
! MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
! GNU General Public License for more details.
!
! You should have received a copy of the GNU General Public License
! along with this program.  If not, see <https: //www.gnu.org/licenses/>
!

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Routines that display Fortran variables on the screen or a file
!
! The module provides the generic [[Display]]. It writes strings,
! scalars, vectors and matrices, each with a message in front.
!
! It also provides line helpers such as `BlankLines`, `DashLine`,
! `DotLine` and `EqualLine`, and `TIMESTAMP`.
!
! The output style comes from a display profile. The default profile is
! `DisplayProfileTerminal`. Use `setDisplayProfile` to change it.

MODULE Display_Method
USE DisplayCardUtility, ONLY: CARD_CHIP_BAD
USE DisplayCardUtility, ONLY: CARD_CHIP_GOOD
USE DisplayCardUtility, ONLY: CARD_CHIP_HIGH
USE DisplayCardUtility, ONLY: CARD_CHIP_PLAIN
USE DisplayCardUtility, ONLY: UTF8_NORM2
USE DisplayCardUtility, ONLY: UTF8_TIMES
USE DisplayCardUtility, ONLY: UTF8_VLINE
USE DisplayCardUtility, ONLY: GetCardChip
USE DisplayCardUtility, ONLY: GetCardHeader
USE DisplayCardUtility, ONLY: IsCardRound
USE DisplayColorUtility, ONLY: IsColorEnabled
USE DisplayValue_Method, ONLY: DisplayValue
USE DisplayValue_Method, ONLY: SetNextCard
USE DisplayValue_Method, ONLY: SetNextCut
USE DisplayValue_Method, ONLY: GetDisplaySettings
USE DisplayValue_Method, ONLY: SetDisplaySettings
USE DisplayValue_Method, ONLY: DisplaySettings_
USE DisplayValue_Method, ONLY: IsItemWaiting
USE DisplayValue_Method, ONLY: TOSTRING
USE GlobalData, ONLY: DPC
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT16
USE GlobalData, ONLY: INT32
USE GlobalData, ONLY: INT64
USE GlobalData, ONLY: INT8
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64
USE GlobalData, ONLY: SPC
USE GlobalData, ONLY: stderr
USE GlobalData, ONLY: stdout
USE, INTRINSIC :: IEEE_ARITHMETIC, ONLY: IEEE_IS_NAN
IMPLICIT NONE
PRIVATE
INTEGER(I4B), PARAMETER :: minRow = 4, minCol = 4

! Name of the type and kind of a value, used in the titles of
! shortened vectors and matrices
INTERFACE TypeLabel
  MODULE PROCEDURE TypeLabel_Real64, TypeLabel_Real32, &
    TypeLabel_Cmplx64, TypeLabel_Cmplx32, TypeLabel_Int64, &
    TypeLabel_Int32, TypeLabel_Int16, TypeLabel_Int8, &
    TypeLabel_Logical, TypeLabel_Str
END INTERFACE TypeLabel

! Chips with a summary of the entries of a vector, for a card
INTERFACE CardStats
  MODULE PROCEDURE CardStats_Real64, CardStats_Real32, &
    CardStats_Cmplx64, CardStats_Cmplx32, CardStats_Int64, &
    CardStats_Int32, CardStats_Int16, CardStats_Int8, &
    CardStats_Logical, CardStats_Str
END INTERFACE CardStats
PUBLIC :: Display, BlankLines, DashLine
PUBLIC :: DotLine, EqualLine
PUBLIC :: TIMESTAMP
PUBLIC :: setDisplayProfile
PUBLIC :: ToString, DisplayValue  !! from DisplayValue_Method

INTEGER(I4B), PARAMETER :: lineLen = 80
!! number of characters written by DashLine, DotLine and EqualLine
CHARACTER(*), PARAMETER :: equal = REPEAT("=", lineLen)
CHARACTER(*), PARAMETER :: dot = REPEAT(".", lineLen)
CHARACTER(*), PARAMETER :: dash = REPEAT("-", lineLen)

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Display profile for the terminal
!
! This constant holds the settings that `Display` uses by default.
! The first call of `Display` loads it.
!
! - Vectors are columns.
! - Titles have an underline.
! - A comma and two blanks separate items on the same line.
! - Strings are not trimmed.
! - Zeros show as numbers.
! - The output unit is `stdout`.
! - Colors are `"AUTO"`: titles, entries and the dots of hidden entries are
!   colored when `stdout` is a terminal.
! - The layout is `"CARD"`: on a terminal with colors, vectors and
!   matrices are cards. See [[Display]].
! - The shape is `"AUTO"`: the ends of the parts of a card are square,
!   unless the environment variable `EASIFEM_DISPLAY_ROUND` is set.
!
! Set the environment variable `NO_COLOR` to switch colors off.
! Use the argument `zeroas` of `setDisplayProfile` to show zeros
! as another string.
!
! Pass it to `setDisplayProfile` to return to these settings.
!
! Examples
!
! - [test 1](|base|Display/examples/setDisplayProfile_test_1.F90)
! - [test 3](|base|Display/examples/setDisplayProfile_test_3.F90)
! - [test 4](|base|Display/examples/setDisplayProfile_test_4.F90)
!
! See also: [[Display_Method:DisplayProfilePrint]]

TYPE(DisplaySettings_), PUBLIC, PARAMETER :: &
  DisplayProfileTerminal = &
  DisplaySettings_(advance="YES", &
                   matsep=",  ", &
                   matseplen=3, &
                   orient="COL", &
                   style="UNDERLINE", &
                   trim="NO", &
                   unit=stdout, &
                   color="AUTO", &
                   layout="CARD", &
                   shape="AUTO")

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Display profile for printed output
!
! This constant has the same settings as
! [[Display_Method:DisplayProfileTerminal]], without colors and
! without cards. Its color setting is `"NEVER"`, its layout `"PLAIN"`.
!
! Changes:
!   - 2026-12-13: color setting `"NEVER"` added
!   - 2026-12-13: layout setting `"PLAIN"` added
!
! Pass it to `setDisplayProfile` to use these settings.
!
! Examples
!
! - [test 1](|base|Display/examples/setDisplayProfile_test_1.F90)
! - [test 3](|base|Display/examples/setDisplayProfile_test_3.F90)
!
! See also: [[Display_Method:DisplayProfileTerminal]]

TYPE(DisplaySettings_), PUBLIC, PARAMETER :: &
  DisplayProfilePrint = &
  DisplaySettings_(advance="YES", &
                   matsep=",  ", &
                   matseplen=3, &
                   orient="COL", &
                   style="UNDERLINE", &
                   trim="NO", &
                   unit=stdout, &
                   color="NEVER", &
                   layout="PLAIN", &
                   shape="AUTO")

! TYPE(DisplaySettings_), PARAMETER :: &
!   DisplayProfileOriginal = DisplaySettings_()

LOGICAL(LGT) :: defaultSettingSet = .FALSE.
!$OMP THREADPRIVATE(defaultSettingSet)
!! True after the settings of this thread are loaded;
!! threadprivate like DEFSET, so each thread loads the profile

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Writes a message and a value on the screen or in a file
!
! `Display` writes a text message, and optionally a value, on `stdout`
! or in a file. The value can be a string, a scalar, a vector or an array.
! The specific procedure follows from the type and rank of `val`.
!
! 1. Strings: `Display(msg)` and `Display(val, msg)`.
! 2. Scalars: real, complex, integer and logical, in all kinds.
! 3. Vectors: real, complex, integer, logical and strings.
! 4. Matrices (rank 2): real, complex, integer and logical.
! 5. Arrays of rank 3 and 4: real, complex, integer and logical.
!
! Every specific procedure takes `msg`, the text written before the
! value. The optional argument `unitNo` selects the output unit. The
! default is the unit of the current display profile, which is
! `stdout` unless `setDisplayProfile` changed it.
!
! The output style comes from the current display profile. The first
! call loads [[Display_Method:DisplayProfileTerminal]]. Call
! `setDisplayProfile` to use another profile.
!
! With OpenMP, each thread has its own settings and its own output
! buffers, so `Display` can be called inside a parallel region. In each
! thread, the first call loads `DisplayProfileTerminal`.
!
! @note
! On `stdout` and `stderr`, long vectors and matrices show only their
! corner entries. Any other unit gets every entry.
! Set the optional argument `full` to `.TRUE.` to show every entry.
! @endnote
!
! A shortened matrix is one block with one number format.
! A column of `...` replaces the hidden columns.
! A row of `:` replaces the hidden rows.
! Its title ends with its shape and type, for example
! `a =  (10x12, Real64)`. A vector shows its length, as in `(30, Real64)`.
! In the title style `NUMBER`, rows and columns show their real index.
!
! With colors on, negative entries are red and zeros are grey.
! NaN and Inf are white on red. Titles and dots have their own colors.
! See [[Display_Method:setDisplayProfile]].
!
! On `stdout` or `stderr` with colors on, a vector or a matrix is a
! card, if the layout of the profile is `"CARD"` (the default):
!
! - a header line: a pill with the name, the shape and the type,
!   for example `a  10x12 | Matrix{Real64}`, and a note such as
!   `showing 8 of 10 rows | 8 of 12 cols`;
! - a box with rounded corners, the row and column numbers, and every
!   second row of entries on a grey band;
! - for a shortened value, a line of chips with a summary: the
!   minimum, maximum, 2-norm, nonzeros and NaN of a real value. Set the
!   optional argument `stats` to `.TRUE.` to get it for any value.
!
! Files, pipes and `advance="NO"` keep the plain layout. So does the
! value that ends a line started with `advance="NO"`.
! The card uses Unicode box drawing characters and the 256-color
! palette. With the shape `"ROUND"`, the pill, chips and bands have
! round ends; they need a Nerd Font. See
! [[Display_Method:setDisplayProfile]].
!
! Changes:
!   - 2026-12-13: shortened matrices in one aligned block; colors
!   - 2026-12-13: shape and type in the title of shortened arrays
!   - 2026-12-13: cards on a terminal; argument `stats`
!   - 2026-12-15: a value after `advance="NO"` keeps its title
!!
! Examples
!
! - [test 1](|base|Display/examples/Display_test_1.F90)
!   strings and a logical scalar
! - [test 2](|base|Display/examples/Display_test_2.F90)
!   real, integer and complex scalars
! - [test 3](|base|Display/examples/Display_test_3.F90)
!   vectors
! - [test 4](|base|Display/examples/Display_test_4.F90)
!   matrices
! - [test 5](|base|Display/examples/Display_test_5.F90)
!   rank 3 and rank 4 arrays
! - [test 10](|base|Display/examples/Display_test_10.F90)
!   calls in an OpenMP parallel region
! - [test 11](|base|Display/examples/Display_test_11.F90)
!   shortened matrices, logical arrays and string vectors
! - [test 12](|base|Display/examples/Display_test_12.F90)
!   alignment of shortened matrices, colors of entries
! - [test 13](|base|Display/examples/Display_test_13.F90)
!   shape, type and real indices of shortened arrays
! - [test 14](|base|Display/examples/Display_test_14.F90)
!   vectors and matrices as cards
! - [test 15](|base|Display/examples/Display_test_15.F90)
!   side by side vectors keep their titles on a terminal
!
! See also: [[Display_Str]], [[Display_Real64]],
! [[Display_Vector_Real64]], [[Display_Mat2_Real64]]

INTERFACE Display
  MODULE PROCEDURE &
    Display_Str, &
    Display_Str2, &
    Display_Real64, &
    Display_Real32, &
    Display_Cmplx64, &
    Display_Cmplx32, &
    Display_Int8, &
    Display_Int16, &
    Display_Int32, &
    Display_Int64, &
    Display_Logical, &
    Display_Vector_Logical, &
    Display_Vector_Str, &
    Display_Vector_Real64, &
    Display_Vector_Real32, &
    Display_Vector_Cmplx64, &
    Display_Vector_Cmplx32, &
    Display_Vector_Int8, &
    Display_Vector_Int16, &
    Display_Vector_Int32, &
    Display_Vector_Int64, &
    Display_Mat2_Real64, &
    Display_Mat2_Real32, &
    Display_Mat2_Cmplx64, &
    Display_Mat2_Cmplx32, &
    Display_Mat2_Int64, &
    Display_Mat2_Int32, &
    Display_Mat2_Int16, &
    Display_Mat2_Int8, &
    Display_Mat2_Bool, &
    Display_Mat3_Real64, &
    Display_Mat3_Real32, &
    Display_Mat3_Cmplx64, &
    Display_Mat3_Cmplx32, &
    Display_Mat3_Int64, &
    Display_Mat3_Int32, &
    Display_Mat3_Int16, &
    Display_Mat3_Int8, &
    Display_Mat3_Bool, &
    Display_Mat4_Real64, &
    Display_Mat4_Real32, &
    Display_Mat4_Cmplx64, &
    Display_Mat4_Cmplx32, &
    Display_Mat4_Int64, &
    Display_Mat4_Int32, &
    Display_Mat4_Int16, &
    Display_Mat4_Int8, &
    Display_Mat4_Bool
END INTERFACE

CONTAINS

!----------------------------------------------------------------------------
!                                                         setDefaultSettings
!----------------------------------------------------------------------------

! Loads `DisplayProfileTerminal` the first time it is called.
! Later calls do nothing. Every `Display` routine calls it first.
! It does nothing after a call of `setDisplayProfile`.

SUBROUTINE setDefaultSettings
  IF (defaultSettingSet) RETURN
  CALL SetDisplaySettings(DisplayProfileTerminal)
  defaultSettingSet = .TRUE.
END SUBROUTINE setDefaultSettings

!----------------------------------------------------------------------------
!                                                             GetDisplayUnit
!----------------------------------------------------------------------------

! Returns `unitNo` if it is present.
! Otherwise returns the unit of the current display profile.

FUNCTION GetDisplayUnit(unitNo) RESULT(ans)
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
  !! unit number given by the caller
  INTEGER(I4B) :: ans
  !! unit number to use
  TYPE(DisplaySettings_) :: ds

  IF (PRESENT(unitNo)) THEN
    ans = unitNo
    RETURN
  END IF
  ds = GetDisplaySettings()
  ans = ds%unit
END FUNCTION GetDisplayUnit

!----------------------------------------------------------------------------
!                                                           GetDisplayOrient
!----------------------------------------------------------------------------

! Returns `"row"` or `"col"`.
! If `orient` is present, a value that starts with `r` or `R` gives
! `"row"`. Otherwise the orient of the current display profile is used.

FUNCTION GetDisplayOrient(orient) RESULT(ans)
  CHARACTER(*), OPTIONAL, INTENT(IN) :: orient
  !! orient given by the caller
  CHARACTER(3) :: ans
  !! `"row"` or `"col"`
  TYPE(DisplaySettings_) :: ds
  LOGICAL(LGT) :: isrow

  IF (PRESENT(orient)) THEN
    isrow = .FALSE.
    IF (LEN(orient) .GT. 0) isrow = SCAN(orient(1:1), "rR") .GT. 0
  ELSE
    ds = GetDisplaySettings()
    isrow = ds%orient .EQ. "ROW"
  END IF
  ans = "col"
  IF (isrow) ans = "row"
END FUNCTION GetDisplayOrient

!----------------------------------------------------------------------------
!                                                          setDisplayProfile
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Changes the settings used by `Display`
!
! This routine first loads all settings of `DispProfile`.
! Then it overrides each setting whose optional argument is present.
! The new settings stay active for all later calls of [[Display]].
! You can call this routine before the first call of `Display`.
!
! @warning
! Settings made with `SetDisplaySettings` before the first call of `Display`
! are lost. The first call of `Display` loads `DisplayProfileTerminal`.
! Use this routine instead, or call `Display` once first.
! @endwarning
!
! @note
! `Display` uses the setting `unit` when its argument `unitNo` is
! absent. Vectors use the setting `orient` when the argument `orient`
! is absent. All routines use the setting `advance` when the argument
! `advance` is absent. Scalars and strings ignore `style`.
! Calls of `DisplayValue` use all settings.
! @endnote
!
! @note
! With OpenMP, each thread has its own settings. This routine changes
! only the settings of the calling thread. In another thread, the first
! call of `Display` loads `DisplayProfileTerminal`.
! @endnote
!
! @note
! `color` sets ANSI colors for titles, entries and the dots.
! Negative entries are red, zeros are grey, NaN and Inf are white on
! red.
! `"AUTO"` colors only `stdout` and `stderr`, and only on a terminal.
! In `"AUTO"`, a non-empty `NO_COLOR` switches colors off.
! A non-empty `FORCE_COLOR` other than `0` switches them on.
! Colors never change the width or the alignment of the output.
! @endnote
!
! @note
! `layout="CARD"` writes vectors and matrices as cards where colors
! are on: on `stdout` or `stderr`, when the output advances.
! `layout="PLAIN"` never writes cards.
! `shape` sets the ends of the header pill, the chips and the row bands
! of a card. `"SQUARE"` gives square ends. `"ROUND"` gives half
! circles, the characters U+E0B6 and U+E0B4 of the Nerd Fonts.
! `"AUTO"` is round if the environment variable
! `EASIFEM_DISPLAY_ROUND` is set, not empty and not `0`.
! @endnote
!
! Changes:
!   - 2026-12-13: argument `color` added
!   - 2026-12-13: arguments `layout` and `shape` added
!
! Examples
!
! - [test 1](|base|Display/examples/setDisplayProfile_test_1.F90)
! - [test 2](|base|Display/examples/setDisplayProfile_test_2.F90)
! - [test 4](|base|Display/examples/setDisplayProfile_test_4.F90)
! - [test 5](|base|Display/examples/setDisplayProfile_test_5.F90)
! - [test 6](|base|Display/examples/setDisplayProfile_test_6.F90)
! - [test 14](|base|Display/examples/Display_test_14.F90)
!
! See also: [[Display]]

SUBROUTINE setDisplayProfile(DispProfile, advance, digmax, &
  & matsep, orient, sep, style, unit, zeroas, color, layout, shape)
  TYPE(DisplaySettings_), INTENT(IN) :: DispProfile
  !! display settings to load first,
  !! for example `DisplayProfileTerminal` or `DisplayProfilePrint`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `"NO"` stays on the same line,
  !! `"YES"` advances to the next line
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: digmax
  !! number of significant digits shown for the element of largest
  !! absolute value
  CHARACTER(*), OPTIONAL, INTENT(IN) :: matsep
  !! string that separates items displayed on the same line
  CHARACTER(*), OPTIONAL, INTENT(IN) :: orient
  !! `"ROW"` displays a vector as a row,
  !! `"COL"` displays a vector as a column
  CHARACTER(*), OPTIONAL, INTENT(IN) :: sep
  !! string that separates the columns of a matrix
  CHARACTER(*), OPTIONAL, INTENT(IN) :: style
  !! title style: `"LEFT"`, `"ABOVE"`, `"PAD"`, `"UNDERLINE"`
  !! or `"NUMBER"`; `"*PAD"` and `"*UNDERLINE"` use `*`;
  !! combine NUMBER with `&`, for example `"ABOVE & NUMBER"`
  !! (at most 22 characters)
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: unit
  !! unit number used by `DisplayValue`, and by `Display` when `unitNo` is
  !! absent
  CHARACTER(*), OPTIONAL, INTENT(IN) :: zeroas
  !! string displayed instead of zeros
  CHARACTER(*), OPTIONAL, INTENT(IN) :: color
  !! ANSI colors: `"AUTO"`, `"ALWAYS"` or `"NEVER"`, in any case
  CHARACTER(*), OPTIONAL, INTENT(IN) :: layout
  !! `"CARD"` writes vectors and matrices as cards where colors are
  !! on, `"PLAIN"` never does
  CHARACTER(*), OPTIONAL, INTENT(IN) :: shape
  !! ends of the header pill, chips and row bands of a card:
  !! `"SQUARE"`, `"ROUND"` (needs a Nerd Font) or `"AUTO"`
  CALL SetDisplaySettings(DispProfile)
  CALL SetDisplaySettings(advance=advance, digmax=digmax, matsep=matsep, &
    & orient = orient, sep = sep, style = style, unit = unit, zeroas = zeroas, &
    & color = color, layout = layout, shape = shape)
  defaultSettingSet = .TRUE.
END SUBROUTINE setDisplayProfile

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Displays a string
!
! This routine is a specific procedure of the generic [[Display]].
! It writes `msg` as one item.
! By default the line ends after `msg`.
!
! @note
! `advance` is `LOGICAL` here, but `CHARACTER` in the other
! `Display` routines. `.TRUE.` acts like `"YES"` and `.FALSE.` like
! `"NO"`. If `advance` is absent, the setting of the current profile
! is used.
! @endnote
!
! Examples
!
! - [test 1](|base|Display/examples/Display_test_1.F90)
!
! See also: [[Display_Str2]]

SUBROUTINE Display_Str(msg, unitno, advance)
  ! Dummy arguments
  CHARACTER(*), INTENT(IN) :: msg
  !! string to display
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
  !! unit number of the output file; default is the current setting
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: advance
  !! if `.FALSE.`, the next output stays on the same line;
  !! default is the current setting
  IF (.NOT. PRESENT(advance)) THEN
    CALL DisplayText(msg=msg, unitNo=unitno)
    RETURN
  END IF

  IF (advance) THEN
    CALL DisplayText(msg=msg, unitNo=unitno, advance="YES")
  ELSE
    CALL DisplayText(msg=msg, unitNo=unitno, advance="NO")
  END IF
END SUBROUTINE Display_Str

!----------------------------------------------------------------------------
!                                                                DisplayText
!----------------------------------------------------------------------------

! Writes `msg` with `DisplayValue` as one item without a title.
! `advance` goes to `DisplayValue` as it is, so any case is accepted.
! If `advance` is absent, the advance of the current profile is used.

SUBROUTINE DisplayText(msg, unitNo, advance)
  CHARACTER(*), INTENT(IN) :: msg
  !! string to display
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
  !! unit number given by the caller
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `"YES"`, `"NO"` or `"DOUBLE"` in any case
  INTEGER(I4B) :: i

  CALL setDefaultSettings
  i = GetDisplayUnit(unitNo)

  CALL DisplayValue(title="", x=msg, FMT='a', unit=i, style="left", &
    & advance = advance)
END SUBROUTINE DisplayText

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Displays a message followed by a string value
!
! This routine is a specific procedure of the generic [[Display]].
! It writes `msg` and then `val`, without a space between them.
! It keeps the blanks at the end of `msg`, like the scalar routines.
! So `msg="name = "` and `val="beam"` give `name = beam`.
! It drops the blanks at the end of `val`.
!
! Examples
!
! - [test 1](|base|Display/examples/Display_test_1.F90)
! - [test 8](|base|Display/examples/Display_test_8.F90)
!
! See also: [[Display_Str]]

SUBROUTINE Display_Str2(val, msg, unitno, advance)
  CHARACTER(*), INTENT(IN) :: val
  !! string written after `msg`
  CHARACTER(*), INTENT(IN) :: msg
  !! text written before `val`
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
  !! unit number of the output file; default is the current setting
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: advance
  !! if `.FALSE.`, the next output stays on the same line;
  !! default is the current setting
  CALL Display(msg=msg//TRIM(val), unitNo=unitNo, advance=advance)
END SUBROUTINE Display_Str2

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Displays a scalar double precision real number
!
! This routine is a specific procedure of the generic [[Display]].
! It writes `msg`, then the value `val`, on the same line.
!
! Examples
!
! - [test 2](|base|Display/examples/Display_test_2.F90)
!
! See also: [[Display_Real32]]

SUBROUTINE Display_Real64(val, msg, unitNo, advance)
  ! Define intent of dummy variables
  REAL(REAL64), INTENT(IN) :: val
  !! double precision real number to display
  CHARACTER(*), INTENT(IN) :: msg
  !! text written before the value
  INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
  !! unit number of the output file; default is `stdout`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `"YES"` ends the line after the value, `"NO"` stays on the line,
  !! `"DOUBLE"` adds an empty line; default is the current setting
#include "./include/Display_Scalar.F90"
END SUBROUTINE Display_Real64

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Displays a scalar single precision real number
!
! This routine is a specific procedure of the generic [[Display]].
! It writes `msg`, then the value `val`, on the same line.
!
! See also: [[Display_Real64]]

SUBROUTINE Display_Real32(val, msg, unitNo, advance)
  ! Define intent of dummy variables
  REAL(REAL32), INTENT(IN) :: val
  !! single precision real number to display
  CHARACTER(*), INTENT(IN) :: msg
  !! text written before the value
  INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
  !! unit number of the output file; default is `stdout`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `"YES"` ends the line after the value, `"NO"` stays on the line,
  !! `"DOUBLE"` adds an empty line; default is the current setting
#include "./include/Display_Scalar.F90"
END SUBROUTINE Display_Real32

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date:   2024-05-17
! summary: Displays a scalar double precision complex number
!
! This routine is a specific procedure of the generic [[Display]].
! It writes `msg`, then the value `val`, on the same line.
!
! Examples
!
! - [test 2](|base|Display/examples/Display_test_2.F90)
!
! See also: [[Display_Cmplx32]]

SUBROUTINE Display_Cmplx64(val, msg, unitNo, advance)
  ! Define intent of dummy variables
  COMPLEX(DPC), INTENT(IN) :: val
  !! double precision complex number to display
  CHARACTER(*), INTENT(IN) :: msg
  !! text written before the value
  INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
  !! unit number of the output file; default is `stdout`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `"YES"` ends the line after the value, `"NO"` stays on the line,
  !! `"DOUBLE"` adds an empty line; default is the current setting
#include "./include/Display_Scalar.F90"
END SUBROUTINE Display_Cmplx64

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date:   2024-05-17
! summary: Displays a scalar single precision complex number
!
! This routine is a specific procedure of the generic [[Display]].
! It writes `msg`, then the value `val`, on the same line.
!
! See also: [[Display_Cmplx64]]

SUBROUTINE Display_Cmplx32(val, msg, unitNo, advance)
  ! Define intent of dummy variables
  COMPLEX(SPC), INTENT(IN) :: val
  !! single precision complex number to display
  CHARACTER(*), INTENT(IN) :: msg
  !! text written before the value
  INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
  !! unit number of the output file; default is `stdout`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `"YES"` ends the line after the value, `"NO"` stays on the line,
  !! `"DOUBLE"` adds an empty line; default is the current setting
#include "./include/Display_Scalar.F90"
END SUBROUTINE Display_Cmplx32

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Displays a scalar 64-bit integer with a message in front
!
! This routine is a specific procedure of the generic [[Display]].
! It writes `msg`, then the value `val`, on the same line.
!
! See also: [[Display_Real64]]

SUBROUTINE Display_Int64(val, msg, unitNo, advance)
  ! Define intent of dummy variables
  INTEGER(INT64), INTENT(IN) :: val
  !! 64-bit integer to display
  CHARACTER(*), INTENT(IN) :: msg
  !! text written before the value
  INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
  !! unit number of the output file; default is `stdout`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `"YES"` ends the line after the value, `"NO"` stays on the line,
  !! `"DOUBLE"` adds an empty line; default is the current setting
#include "./include/Display_Scalar.F90"
END SUBROUTINE Display_Int64

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Displays a scalar 32-bit integer with a message in front
!
! This routine is a specific procedure of the generic [[Display]].
! It writes `msg`, then the value `val`, on the same line.
!
! Examples
!
! - [test 2](|base|Display/examples/Display_test_2.F90)
!
! See also: [[Display_Int16]], [[Display_Int64]]

SUBROUTINE Display_Int32(val, msg, unitNo, advance)
  ! Define intent of dummy variables
  INTEGER(INT32), INTENT(IN) :: val
  !! 32-bit integer to display
  CHARACTER(*), INTENT(IN) :: msg
  !! text written before the value
  INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
  !! unit number of the output file; default is `stdout`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `"YES"` ends the line after the value, `"NO"` stays on the line,
  !! `"DOUBLE"` adds an empty line; default is the current setting
#include "./include/Display_Scalar.F90"
END SUBROUTINE Display_Int32

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Displays a scalar 16-bit integer with a message in front
!
! This routine is a specific procedure of the generic [[Display]].
! It writes `msg`, then the value `val`, on the same line.
!
! See also: [[Display_Int32]], [[Display_Int8]]

SUBROUTINE Display_Int16(val, msg, unitNo, advance)
  ! Define intent of dummy variables
  INTEGER(INT16), INTENT(IN) :: val
  !! 16-bit integer to display
  CHARACTER(*), INTENT(IN) :: msg
  !! text written before the value
  INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
  !! unit number of the output file; default is `stdout`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `"YES"` ends the line after the value, `"NO"` stays on the line,
  !! `"DOUBLE"` adds an empty line; default is the current setting
#include "./include/Display_Scalar.F90"
END SUBROUTINE Display_Int16

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Displays a scalar 8-bit integer with a message in front
!
! This routine is a specific procedure of the generic [[Display]].
! It writes `msg`, then the value `val`, on the same line.
!
! See also: [[Display_Int16]]

SUBROUTINE Display_Int8(val, msg, unitNo, advance)
  ! Define intent of dummy variables
  INTEGER(INT8), INTENT(IN) :: val
  !! 8-bit integer to display
  CHARACTER(*), INTENT(IN) :: msg
  !! text written before the value
  INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
  !! unit number of the output file; default is `stdout`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `"YES"` ends the line after the value, `"NO"` stays on the line,
  !! `"DOUBLE"` adds an empty line; default is the current setting
#include "./include/Display_Scalar.F90"
END SUBROUTINE Display_Int8

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Displays a scalar logical value with a message in front
!
! This routine is a specific procedure of the generic [[Display]].
! It writes `msg`, then the word `TRUE` or `FALSE`, on the same line.
! It drops the blanks at the end of `msg` and puts one blank before
! the word, so `msg="a:"` and `msg="a: "` both give `a: TRUE`.
!
! Examples
!
! - [test 1](|base|Display/examples/Display_test_1.F90)
!
! See also: [[Display_Vector_Logical]]

SUBROUTINE Display_Logical(val, msg, unitNo, advance)
  ! Define intent of dummy variables
  LOGICAL(LGT), INTENT(IN) :: val
  !! logical value to display
  CHARACTER(*), INTENT(IN) :: msg
  !! text written before the value
  INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
  !! unit number of the output file; default is `stdout`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `"YES"` ends the line after the value, `"NO"` stays on the line,
  !! `"DOUBLE"` adds an empty line; default is the current setting

  IF (val) THEN
    CALL DisplayText(msg=TRIM(msg)//" TRUE", unitNo=unitNo, &
      & advance = advance)
  ELSE
    CALL DisplayText(msg=TRIM(msg)//" FALSE", unitNo=unitNo, &
      & advance = advance)
  END IF
END SUBROUTINE Display_Logical

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Displays a vector of logical values
!
! This routine is a specific procedure of the generic [[Display]].
! It writes `msg`, then the vector `val`.
! By default the vector is a column below the message.
! If `orient` starts with `r` or `R`, the vector is a row.
!
! @note
! On `stdout` and `stderr`, a vector with more than 8 entries shows
! only its first 4 and last 4 entries.
! Set `full` to `.TRUE.` to show every entry.
! Any other unit gets every entry.
! @endnote
!
! Examples
!
! - [test 3](|base|Display/examples/Display_test_3.F90)
!
! See also: [[Display_Logical]]

SUBROUTINE Display_Vector_Logical(val, msg, unitNo, orient, full, advance, &
  & stats)
  ! Define intent of dummy variables
  LOGICAL(LGT), INTENT(IN) :: val(:)
  !! logical vector to display
  CHARACTER(*), INTENT(IN) :: msg
  !! text written above the vector
  INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
  !! unit number of the output file; default is `stdout`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: orient
  !! `"row"` writes a row, `"col"` writes a column;
  !! default is the orient of the display profile (`"col"`)
  LOGICAL(LGT), INTENT(IN), OPTIONAL :: full
  !! if `.TRUE.`, writes every entry on `stdout`; default is `.FALSE.`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `"YES"` ends the line after the vector, `"NO"` stays on the line,
  !! `"DOUBLE"` adds an empty line; default is the current setting
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: stats
  !! if `.TRUE.`, a card ends with a summary even if no entry is
  !! hidden; default is `.FALSE.`
#include "./include/Display_Vector.F90"
END SUBROUTINE Display_Vector_Logical

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: Displays a vector of strings
!
! This routine is a specific procedure of the generic [[Display]].
! It writes `msg`, then the vector `val`.
! By default the vector is a column below the message.
! If `orient` starts with `r` or `R`, the vector is a row.
! Each entry keeps its blanks, because the display profiles do not
! trim strings.
!
! @note
! On `stdout` and `stderr`, a vector with more than 8 entries shows
! only its first 4 and last 4 entries.
! Set `full` to `.TRUE.` to show every entry.
! Any other unit gets every entry.
! @endnote
!
! Examples
!
! - [test 11](|base|Display/examples/Display_test_11.F90)
!
! See also: [[Display_Str2]], [[Display_Vector_Logical]]

SUBROUTINE Display_Vector_Str(val, msg, unitNo, orient, full, advance, &
  & stats)
  ! Define intent of dummy variables
  CHARACTER(*), INTENT(IN) :: val(:)
  !! vector of strings to display
  CHARACTER(*), INTENT(IN) :: msg
  !! text written above the vector
  INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
  !! unit number of the output file; default is `stdout`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: orient
  !! `"row"` writes a row, `"col"` writes a column;
  !! default is the orient of the display profile (`"col"`)
  LOGICAL(LGT), INTENT(IN), OPTIONAL :: full
  !! if `.TRUE.`, writes every entry on `stdout`; default is `.FALSE.`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `"YES"` ends the line after the vector, `"NO"` stays on the line,
  !! `"DOUBLE"` adds an empty line; default is the current setting
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: stats
  !! if `.TRUE.`, a card ends with a summary even if no entry is
  !! hidden; default is `.FALSE.`
#include "./include/Display_Vector.F90"
END SUBROUTINE Display_Vector_Str

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Displays a vector of double precision real numbers
!
! This routine is a specific procedure of the generic [[Display]].
! It writes `msg`, then the vector `val`.
! By default the vector is a column below the message.
! If `orient` starts with `r` or `R`, the vector is a row.
!
! @note
! On `stdout` and `stderr`, a vector with more than 8 entries shows
! only its first 4 and last 4 entries.
! Set `full` to `.TRUE.` to show every entry.
! Any other unit gets every entry.
! @endnote
!
! Examples
!
! - [test 3](|base|Display/examples/Display_test_3.F90)
!
! See also: [[Display_Vector_Real32]]

SUBROUTINE Display_Vector_Real64(val, msg, unitNo, orient, full, advance, &
  & stats)
  ! Define intent of dummy variables
  REAL(REAL64), INTENT(IN) :: val(:)
  !! double precision real vector to display
  CHARACTER(*), INTENT(IN) :: msg
  !! text written above the vector
  INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
  !! unit number of the output file; default is `stdout`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: orient
  !! `"row"` writes a row, `"col"` writes a column;
  !! default is the orient of the display profile (`"col"`)
  LOGICAL(LGT), INTENT(IN), OPTIONAL :: full
  !! if `.TRUE.`, writes every entry on `stdout`; default is `.FALSE.`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `"YES"` ends the line after the vector, `"NO"` stays on the line,
  !! `"DOUBLE"` adds an empty line; default is the current setting
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: stats
  !! if `.TRUE.`, a card ends with a summary even if no entry is
  !! hidden; default is `.FALSE.`
#include "./include/Display_Vector.F90"
END SUBROUTINE Display_Vector_Real64

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Displays a vector of single precision real numbers
!
! This routine is a specific procedure of the generic [[Display]].
! It writes `msg`, then the vector `val`.
! By default the vector is a column below the message.
! If `orient` starts with `r` or `R`, the vector is a row.
!
! @note
! On `stdout` and `stderr`, a vector with more than 8 entries shows
! only its first 4 and last 4 entries.
! Set `full` to `.TRUE.` to show every entry.
! Any other unit gets every entry.
! @endnote
!
! See also: [[Display_Vector_Real64]]

SUBROUTINE Display_Vector_Real32(val, msg, unitNo, orient, full, advance, &
  & stats)
  ! Define intent of dummy variables
  REAL(REAL32), INTENT(IN) :: val(:)
  !! single precision real vector to display
  CHARACTER(*), INTENT(IN) :: msg
  !! text written above the vector
  INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
  !! unit number of the output file; default is `stdout`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: orient
  !! `"row"` writes a row, `"col"` writes a column;
  !! default is the orient of the display profile (`"col"`)
  LOGICAL(LGT), INTENT(IN), OPTIONAL :: full
  !! if `.TRUE.`, writes every entry on `stdout`; default is `.FALSE.`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `"YES"` ends the line after the vector, `"NO"` stays on the line,
  !! `"DOUBLE"` adds an empty line; default is the current setting
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: stats
  !! if `.TRUE.`, a card ends with a summary even if no entry is
  !! hidden; default is `.FALSE.`
#include "./include/Display_Vector.F90"
END SUBROUTINE Display_Vector_Real32

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date:  2024-05-17
! summary: Displays a vector of double precision complex numbers
!
! This routine is a specific procedure of the generic [[Display]].
! It writes `msg`, then the vector `val`.
! By default the vector is a column below the message.
! If `orient` starts with `r` or `R`, the vector is a row.
!
! @note
! On `stdout` and `stderr`, a vector with more than 8 entries shows
! only its first 4 and last 4 entries.
! Set `full` to `.TRUE.` to show every entry.
! Any other unit gets every entry.
! @endnote
!
! Examples
!
! - [test 3](|base|Display/examples/Display_test_3.F90)
!
! See also: [[Display_Vector_Cmplx32]]

SUBROUTINE Display_Vector_Cmplx64(val, msg, unitNo, orient, full, advance, &
  & stats)
  ! Define intent of dummy variables
  COMPLEX(DPC), INTENT(IN) :: val(:)
  !! double precision complex vector to display
  CHARACTER(*), INTENT(IN) :: msg
  !! text written above the vector
  INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
  !! unit number of the output file; default is `stdout`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: orient
  !! `"row"` writes a row, `"col"` writes a column;
  !! default is the orient of the display profile (`"col"`)
  LOGICAL(LGT), INTENT(IN), OPTIONAL :: full
  !! if `.TRUE.`, writes every entry on `stdout`; default is `.FALSE.`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `"YES"` ends the line after the vector, `"NO"` stays on the line,
  !! `"DOUBLE"` adds an empty line; default is the current setting
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: stats
  !! if `.TRUE.`, a card ends with a summary even if no entry is
  !! hidden; default is `.FALSE.`
#include "./include/Display_Vector.F90"
END SUBROUTINE Display_Vector_Cmplx64

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date:  2024-05-17
! summary: Displays a vector of single precision complex numbers
!
! This routine is a specific procedure of the generic [[Display]].
! It writes `msg`, then the vector `val`.
! By default the vector is a column below the message.
! If `orient` starts with `r` or `R`, the vector is a row.
!
! @note
! On `stdout` and `stderr`, a vector with more than 8 entries shows
! only its first 4 and last 4 entries.
! Set `full` to `.TRUE.` to show every entry.
! Any other unit gets every entry.
! @endnote
!
! See also: [[Display_Vector_Cmplx64]]

SUBROUTINE Display_Vector_Cmplx32(val, msg, unitNo, orient, full, advance, &
  & stats)
  ! Define intent of dummy variables
  COMPLEX(SPC), INTENT(IN) :: val(:)
  !! single precision complex vector to display
  CHARACTER(*), INTENT(IN) :: msg
  !! text written above the vector
  INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
  !! unit number of the output file; default is `stdout`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: orient
  !! `"row"` writes a row, `"col"` writes a column;
  !! default is the orient of the display profile (`"col"`)
  LOGICAL(LGT), INTENT(IN), OPTIONAL :: full
  !! if `.TRUE.`, writes every entry on `stdout`; default is `.FALSE.`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `"YES"` ends the line after the vector, `"NO"` stays on the line,
  !! `"DOUBLE"` adds an empty line; default is the current setting
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: stats
  !! if `.TRUE.`, a card ends with a summary even if no entry is
  !! hidden; default is `.FALSE.`
#include "./include/Display_Vector.F90"
END SUBROUTINE Display_Vector_Cmplx32

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Displays a vector of 32-bit integers
!
! This routine is a specific procedure of the generic [[Display]].
! It writes `msg`, then the vector `val`.
! By default the vector is a column below the message.
! If `orient` starts with `r` or `R`, the vector is a row.
!
! @note
! On `stdout` and `stderr`, a vector with more than 8 entries shows
! only its first 4 and last 4 entries.
! Set `full` to `.TRUE.` to show every entry.
! Any other unit gets every entry.
! @endnote
!
! Examples
!
! - [test 3](|base|Display/examples/Display_test_3.F90)
!
! See also: [[Display_Vector_Real64]]

SUBROUTINE Display_Vector_Int32(val, msg, unitNo, orient, full, advance, &
  & stats)
  ! Define intent of dummy variables
  INTEGER(INT32), INTENT(IN) :: val(:)
  !! 32-bit integer vector to display
  CHARACTER(*), INTENT(IN) :: msg
  !! text written above the vector
  INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
  !! unit number of the output file; default is `stdout`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: orient
  !! `"row"` writes a row, `"col"` writes a column;
  !! default is the orient of the display profile (`"col"`)
  LOGICAL(LGT), INTENT(IN), OPTIONAL :: full
  !! if `.TRUE.`, writes every entry on `stdout`; default is `.FALSE.`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `"YES"` ends the line after the vector, `"NO"` stays on the line,
  !! `"DOUBLE"` adds an empty line; default is the current setting
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: stats
  !! if `.TRUE.`, a card ends with a summary even if no entry is
  !! hidden; default is `.FALSE.`
#include "./include/Display_Vector.F90"
END SUBROUTINE Display_Vector_Int32

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Displays a vector of 64-bit integers
!
! This routine is a specific procedure of the generic [[Display]].
! It writes `msg`, then the vector `val`.
! By default the vector is a column below the message.
! If `orient` starts with `r` or `R`, the vector is a row.
!
! @note
! On `stdout` and `stderr`, a vector with more than 8 entries shows
! only its first 4 and last 4 entries.
! Set `full` to `.TRUE.` to show every entry.
! Any other unit gets every entry.
! @endnote
!
! See also: [[Display_Vector_Int32]]

SUBROUTINE Display_Vector_Int64(val, msg, unitNo, orient, full, advance, &
  & stats)
  ! Define intent of dummy variables
  INTEGER(INT64), INTENT(IN) :: val(:)
  !! 64-bit integer vector to display
  CHARACTER(*), INTENT(IN) :: msg
  !! text written above the vector
  INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
  !! unit number of the output file; default is `stdout`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: orient
  !! `"row"` writes a row, `"col"` writes a column;
  !! default is the orient of the display profile (`"col"`)
  LOGICAL(LGT), INTENT(IN), OPTIONAL :: full
  !! if `.TRUE.`, writes every entry on `stdout`; default is `.FALSE.`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `"YES"` ends the line after the vector, `"NO"` stays on the line,
  !! `"DOUBLE"` adds an empty line; default is the current setting
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: stats
  !! if `.TRUE.`, a card ends with a summary even if no entry is
  !! hidden; default is `.FALSE.`
#include "./include/Display_Vector.F90"
END SUBROUTINE Display_Vector_Int64

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Displays a vector of 16-bit integers
!
! This routine is a specific procedure of the generic [[Display]].
! It writes `msg`, then the vector `val`.
! By default the vector is a column below the message.
! If `orient` starts with `r` or `R`, the vector is a row.
!
! @note
! On `stdout` and `stderr`, a vector with more than 8 entries shows
! only its first 4 and last 4 entries.
! Set `full` to `.TRUE.` to show every entry.
! Any other unit gets every entry.
! @endnote
!
! See also: [[Display_Vector_Int32]]

SUBROUTINE Display_Vector_Int16(val, msg, unitNo, orient, full, advance, &
  & stats)
  ! Define intent of dummy variables
  INTEGER(INT16), INTENT(IN) :: val(:)
  !! 16-bit integer vector to display
  CHARACTER(*), INTENT(IN) :: msg
  !! text written above the vector
  INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
  !! unit number of the output file; default is `stdout`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: orient
  !! `"row"` writes a row, `"col"` writes a column;
  !! default is the orient of the display profile (`"col"`)
  LOGICAL(LGT), INTENT(IN), OPTIONAL :: full
  !! if `.TRUE.`, writes every entry on `stdout`; default is `.FALSE.`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `"YES"` ends the line after the vector, `"NO"` stays on the line,
  !! `"DOUBLE"` adds an empty line; default is the current setting
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: stats
  !! if `.TRUE.`, a card ends with a summary even if no entry is
  !! hidden; default is `.FALSE.`
#include "./include/Display_Vector.F90"
END SUBROUTINE Display_Vector_Int16

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Displays a vector of 8-bit integers
!
! This routine is a specific procedure of the generic [[Display]].
! It writes `msg`, then the vector `val`.
! By default the vector is a column below the message.
! If `orient` starts with `r` or `R`, the vector is a row.
!
! @note
! On `stdout` and `stderr`, a vector with more than 8 entries shows
! only its first 4 and last 4 entries.
! Set `full` to `.TRUE.` to show every entry.
! Any other unit gets every entry.
! @endnote
!
! See also: [[Display_Vector_Int32]]

SUBROUTINE Display_Vector_Int8(val, msg, unitNo, orient, full, advance, &
  & stats)
  ! Define intent of dummy variables
  INTEGER(INT8), INTENT(IN) :: val(:)
  !! 8-bit integer vector to display
  CHARACTER(*), INTENT(IN) :: msg
  !! text written above the vector
  INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
  !! unit number of the output file; default is `stdout`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: orient
  !! `"row"` writes a row, `"col"` writes a column;
  !! default is the orient of the display profile (`"col"`)
  LOGICAL(LGT), INTENT(IN), OPTIONAL :: full
  !! if `.TRUE.`, writes every entry on `stdout`; default is `.FALSE.`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `"YES"` ends the line after the vector, `"NO"` stays on the line,
  !! `"DOUBLE"` adds an empty line; default is the current setting
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: stats
  !! if `.TRUE.`, a card ends with a summary even if no entry is
  !! hidden; default is `.FALSE.`
#include "./include/Display_Vector.F90"
END SUBROUTINE Display_Vector_Int8

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Displays a matrix of double precision real numbers
!
! This routine is a specific procedure of the generic [[Display]].
! It writes `msg`, then the matrix `val` row by row.
!
! @note
! On `stdout` and `stderr`, the routine shortens a matrix with more
! than 8 rows or more than 8 columns. It shows the first and last
! 4 rows of a long matrix, and the first and last 4 columns of a
! wide one.
! Set `full` to `.TRUE.` to show every entry.
! Any other unit gets every entry.
! @endnote
!
! Examples
!
! - [test 4](|base|Display/examples/Display_test_4.F90)
!
! See also: [[Display_Mat2_Real32]]

SUBROUTINE Display_Mat2_Real64(Val, msg, unitNo, full, advance, stats)
  !   Define intent of dummy variables
  REAL(REAL64), DIMENSION(:, :), INTENT(IN) :: Val
  !! double precision real matrix to display
  CHARACTER(*), INTENT(IN) :: msg
  !! text written above the matrix
  INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
  !! unit number of the output file; default is `stdout`
  LOGICAL(LGT), INTENT(IN), OPTIONAL :: full
  !! if `.TRUE.`, writes every entry on `stdout`; default is `.FALSE.`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `"YES"` ends the line after the matrix. `"NO"` puts the next output
  !! on the right. `"DOUBLE"` adds an empty line.
  !! Default is the current setting.
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: stats
  !! if `.TRUE.`, a card ends with a summary even if no entry is
  !! hidden; default is `.FALSE.`
#include "./include/Display_Mat2.F90"
END SUBROUTINE Display_Mat2_Real64

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Displays a matrix of single precision real numbers
!
! This routine is a specific procedure of the generic [[Display]].
! It writes `msg`, then the matrix `val` row by row.
!
! @note
! On `stdout` and `stderr`, the routine shortens a matrix with more
! than 8 rows or more than 8 columns. It shows the first and last
! 4 rows of a long matrix, and the first and last 4 columns of a
! wide one.
! Set `full` to `.TRUE.` to show every entry.
! Any other unit gets every entry.
! @endnote
!
! See also: [[Display_Mat2_Real64]]

SUBROUTINE Display_Mat2_Real32(Val, msg, unitNo, full, advance, stats)
  !   Define intent of dummy variables
  REAL(REAL32), DIMENSION(:, :), INTENT(IN) :: Val
  !! single precision real matrix to display
  CHARACTER(*), INTENT(IN) :: msg
  !! text written above the matrix
  INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
  !! unit number of the output file; default is `stdout`
  LOGICAL(LGT), INTENT(IN), OPTIONAL :: full
  !! if `.TRUE.`, writes every entry on `stdout`; default is `.FALSE.`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `"YES"` ends the line after the matrix. `"NO"` puts the next output
  !! on the right. `"DOUBLE"` adds an empty line.
  !! Default is the current setting.
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: stats
  !! if `.TRUE.`, a card ends with a summary even if no entry is
  !! hidden; default is `.FALSE.`
#include "./include/Display_Mat2.F90"
END SUBROUTINE Display_Mat2_Real32

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date:  2024-05-17
! summary: Displays a matrix of double precision complex numbers
!
! This routine is a specific procedure of the generic [[Display]].
! It writes `msg`, then the matrix `val` row by row.
!
! @note
! On `stdout` and `stderr`, the routine shortens a matrix with more
! than 8 rows or more than 8 columns. It shows the first and last
! 4 rows of a long matrix, and the first and last 4 columns of a
! wide one.
! Set `full` to `.TRUE.` to show every entry.
! Any other unit gets every entry.
! @endnote
!
! Examples
!
! - [test 4](|base|Display/examples/Display_test_4.F90)
!
! See also: [[Display_Mat2_Cmplx32]]

SUBROUTINE Display_Mat2_Cmplx64(Val, msg, unitNo, full, advance, stats)
  !   Define intent of dummy variables
  COMPLEX(DPC), INTENT(IN) :: Val(:, :)
  !! double precision complex matrix to display
  CHARACTER(*), INTENT(IN) :: msg
  !! text written above the matrix
  INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
  !! unit number of the output file; default is `stdout`
  LOGICAL(LGT), INTENT(IN), OPTIONAL :: full
  !! if `.TRUE.`, writes every entry on `stdout`; default is `.FALSE.`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `"YES"` ends the line after the matrix. `"NO"` puts the next output
  !! on the right. `"DOUBLE"` adds an empty line.
  !! Default is the current setting.
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: stats
  !! if `.TRUE.`, a card ends with a summary even if no entry is
  !! hidden; default is `.FALSE.`
#include "./include/Display_Mat2.F90"
END SUBROUTINE Display_Mat2_Cmplx64

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date:  2024-05-17
! summary: Displays a matrix of single precision complex numbers
!
! This routine is a specific procedure of the generic [[Display]].
! It writes `msg`, then the matrix `val` row by row.
!
! @note
! On `stdout` and `stderr`, the routine shortens a matrix with more
! than 8 rows or more than 8 columns. It shows the first and last
! 4 rows of a long matrix, and the first and last 4 columns of a
! wide one.
! Set `full` to `.TRUE.` to show every entry.
! Any other unit gets every entry.
! @endnote
!
! See also: [[Display_Mat2_Cmplx64]]

SUBROUTINE Display_Mat2_Cmplx32(Val, msg, unitNo, full, advance, stats)
  !   Define intent of dummy variables
  COMPLEX(SPC), INTENT(IN) :: Val(:, :)
  !! single precision complex matrix to display
  CHARACTER(*), INTENT(IN) :: msg
  !! text written above the matrix
  INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
  !! unit number of the output file; default is `stdout`
  LOGICAL(LGT), INTENT(IN), OPTIONAL :: full
  !! if `.TRUE.`, writes every entry on `stdout`; default is `.FALSE.`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `"YES"` ends the line after the matrix. `"NO"` puts the next output
  !! on the right. `"DOUBLE"` adds an empty line.
  !! Default is the current setting.
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: stats
  !! if `.TRUE.`, a card ends with a summary even if no entry is
  !! hidden; default is `.FALSE.`
#include "./include/Display_Mat2.F90"
END SUBROUTINE Display_Mat2_Cmplx32

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Displays a matrix of 64-bit integers
!
! This routine is a specific procedure of the generic [[Display]].
! It writes `msg`, then the matrix `val` row by row.
!
! @note
! On `stdout` and `stderr`, the routine shortens a matrix with more
! than 8 rows or more than 8 columns. It shows the first and last
! 4 rows of a long matrix, and the first and last 4 columns of a
! wide one.
! Set `full` to `.TRUE.` to show every entry.
! Any other unit gets every entry.
! @endnote
!
! See also: [[Display_Mat2_Int32]]

SUBROUTINE Display_Mat2_Int64(Val, msg, unitNo, full, advance, stats)
  !   Define intent of dummy variables
  INTEGER(INT64), DIMENSION(:, :), INTENT(IN) :: Val
  !! 64-bit integer matrix to display
  CHARACTER(*), INTENT(IN) :: msg
  !! text written above the matrix
  INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
  !! unit number of the output file; default is `stdout`
  LOGICAL(LGT), INTENT(IN), OPTIONAL :: full
  !! if `.TRUE.`, writes every entry on `stdout`; default is `.FALSE.`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `"YES"` ends the line after the matrix. `"NO"` puts the next output
  !! on the right. `"DOUBLE"` adds an empty line.
  !! Default is the current setting.
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: stats
  !! if `.TRUE.`, a card ends with a summary even if no entry is
  !! hidden; default is `.FALSE.`
#include "./include/Display_Mat2.F90"
END SUBROUTINE Display_Mat2_Int64

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Displays a matrix of 32-bit integers
!
! This routine is a specific procedure of the generic [[Display]].
! It writes `msg`, then the matrix `val` row by row.
!
! @note
! On `stdout` and `stderr`, the routine shortens a matrix with more
! than 8 rows or more than 8 columns. It shows the first and last
! 4 rows of a long matrix, and the first and last 4 columns of a
! wide one.
! Set `full` to `.TRUE.` to show every entry.
! Any other unit gets every entry.
! @endnote
!
! Examples
!
! - [test 4](|base|Display/examples/Display_test_4.F90)
!
! See also: [[Display_Mat2_Int64]]

SUBROUTINE Display_Mat2_Int32(Val, msg, unitNo, full, advance, stats)
  !   Define intent of dummy variables
  INTEGER(INT32), DIMENSION(:, :), INTENT(IN) :: Val
  !! 32-bit integer matrix to display
  CHARACTER(*), INTENT(IN) :: msg
  !! text written above the matrix
  INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
  !! unit number of the output file; default is `stdout`
  LOGICAL(LGT), INTENT(IN), OPTIONAL :: full
  !! if `.TRUE.`, writes every entry on `stdout`; default is `.FALSE.`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `"YES"` ends the line after the matrix. `"NO"` puts the next output
  !! on the right. `"DOUBLE"` adds an empty line.
  !! Default is the current setting.
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: stats
  !! if `.TRUE.`, a card ends with a summary even if no entry is
  !! hidden; default is `.FALSE.`
#include "./include/Display_Mat2.F90"
END SUBROUTINE Display_Mat2_Int32

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Displays a matrix of 16-bit integers
!
! This routine is a specific procedure of the generic [[Display]].
! It writes `msg`, then the matrix `val` row by row.
!
! @note
! On `stdout` and `stderr`, the routine shortens a matrix with more
! than 8 rows or more than 8 columns. It shows the first and last
! 4 rows of a long matrix, and the first and last 4 columns of a
! wide one.
! Set `full` to `.TRUE.` to show every entry.
! Any other unit gets every entry.
! @endnote
!
! See also: [[Display_Mat2_Int32]]

SUBROUTINE Display_Mat2_Int16(Val, msg, unitNo, full, advance, stats)
  !   Define intent of dummy variables
  INTEGER(INT16), DIMENSION(:, :), INTENT(IN) :: Val
  !! 16-bit integer matrix to display
  CHARACTER(*), INTENT(IN) :: msg
  !! text written above the matrix
  INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
  !! unit number of the output file; default is `stdout`
  LOGICAL(LGT), INTENT(IN), OPTIONAL :: full
  !! if `.TRUE.`, writes every entry on `stdout`; default is `.FALSE.`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `"YES"` ends the line after the matrix. `"NO"` puts the next output
  !! on the right. `"DOUBLE"` adds an empty line.
  !! Default is the current setting.
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: stats
  !! if `.TRUE.`, a card ends with a summary even if no entry is
  !! hidden; default is `.FALSE.`
#include "./include/Display_Mat2.F90"
END SUBROUTINE Display_Mat2_Int16

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Displays a matrix of 8-bit integers
!
! This routine is a specific procedure of the generic [[Display]].
! It writes `msg`, then the matrix `val` row by row.
!
! @note
! On `stdout` and `stderr`, the routine shortens a matrix with more
! than 8 rows or more than 8 columns. It shows the first and last
! 4 rows of a long matrix, and the first and last 4 columns of a
! wide one.
! Set `full` to `.TRUE.` to show every entry.
! Any other unit gets every entry.
! @endnote
!
! See also: [[Display_Mat2_Int16]]

SUBROUTINE Display_Mat2_Int8(Val, msg, unitNo, full, advance, stats)
  !   Define intent of dummy variables
  INTEGER(INT8), DIMENSION(:, :), INTENT(IN) :: Val
  !! 8-bit integer matrix to display
  CHARACTER(*), INTENT(IN) :: msg
  !! text written above the matrix
  INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
  !! unit number of the output file; default is `stdout`
  LOGICAL(LGT), INTENT(IN), OPTIONAL :: full
  !! if `.TRUE.`, writes every entry on `stdout`; default is `.FALSE.`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `"YES"` ends the line after the matrix. `"NO"` puts the next output
  !! on the right. `"DOUBLE"` adds an empty line.
  !! Default is the current setting.
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: stats
  !! if `.TRUE.`, a card ends with a summary even if no entry is
  !! hidden; default is `.FALSE.`
#include "./include/Display_Mat2.F90"
END SUBROUTINE Display_Mat2_Int8

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Displays a matrix of logical values
!
! This routine is a specific procedure of the generic [[Display]].
! It writes `msg`, then the matrix `val` row by row.
!
! @note
! On `stdout` and `stderr`, the routine shortens a matrix with more
! than 8 rows or more than 8 columns. It shows the first and last
! 4 rows of a long matrix, and the first and last 4 columns of a
! wide one.
! Set `full` to `.TRUE.` to show every entry.
! Any other unit gets every entry.
! @endnote
!
! Examples
!
! - [test 4](|base|Display/examples/Display_test_4.F90)
!
! See also: [[Display_Mat2_Int32]]

SUBROUTINE Display_Mat2_Bool(Val, msg, unitNo, full, advance, stats)
  !   Define intent of dummy variables
  LOGICAL(LGT), DIMENSION(:, :), INTENT(IN) :: Val
  !! logical matrix to display
  CHARACTER(*), INTENT(IN) :: msg
  !! text written above the matrix
  INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
  !! unit number of the output file; default is `stdout`
  LOGICAL(LGT), INTENT(IN), OPTIONAL :: full
  !! if `.TRUE.`, writes every entry on `stdout`; default is `.FALSE.`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `"YES"` ends the line after the matrix. `"NO"` puts the next output
  !! on the right. `"DOUBLE"` adds an empty line.
  !! Default is the current setting.
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: stats
  !! if `.TRUE.`, a card ends with a summary even if no entry is
  !! hidden; default is `.FALSE.`
#include "./include/Display_Mat2.F90"
END SUBROUTINE Display_Mat2_Bool

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Displays a rank 3 array of double precision real numbers
!
! This routine is a specific procedure of the generic [[Display]].
! It displays `val` as a list of matrices, one for each index of the
! third dimension.
!
! Above each matrix `val(:, :, j)` it writes `msg( :, :, j ) = `.
!
! Examples
!
! - [test 5](|base|Display/examples/Display_test_5.F90)
!
! See also: [[Display_Mat2_Real64]]

SUBROUTINE Display_Mat3_Real64(Val, msg, unitNo, full, advance)
  !   Define intent of dummy variables
  REAL(REAL64), INTENT(IN) :: Val(:, :, :)
  !! double precision real array to display
  CHARACTER(*), INTENT(IN) :: msg
  !! text written above each matrix
  INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
  !! unit number of the output file; default is `stdout`
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: full
  !! if `.TRUE.`, writes every entry on `stdout`; default is `.FALSE.`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `"YES"` ends the line after each matrix. `"NO"` puts the next output
  !! on the right. `"DOUBLE"` adds an empty line.
  !! Default is the current setting.
#include "./include/Display_Mat3.F90"
END SUBROUTINE Display_Mat3_Real64

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Displays a rank 3 array of single precision real numbers
!
! This routine is a specific procedure of the generic [[Display]].
! It displays `val` as a list of matrices, one for each index of the
! third dimension.
!
! Above each matrix `val(:, :, j)` it writes `msg( :, :, j ) = `.
!
! See also: [[Display_Mat3_Real64]]

SUBROUTINE Display_Mat3_Real32(Val, msg, unitNo, full, advance)
  !   Define intent of dummy variables
  REAL(REAL32), INTENT(IN) :: Val(:, :, :)
  !! single precision real array to display
  CHARACTER(*), INTENT(IN) :: msg
  !! text written above each matrix
  INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
  !! unit number of the output file; default is `stdout`
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: full
  !! if `.TRUE.`, writes every entry on `stdout`; default is `.FALSE.`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `"YES"` ends the line after each matrix. `"NO"` puts the next output
  !! on the right. `"DOUBLE"` adds an empty line.
  !! Default is the current setting.
#include "./include/Display_Mat3.F90"
END SUBROUTINE Display_Mat3_Real32

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date:  2024-05-17
! summary: Displays a rank 3 array of double precision complex numbers
!
! This routine is a specific procedure of the generic [[Display]].
! It displays `val` as a list of matrices, one for each index of the
! third dimension.
!
! Above each matrix `val(:, :, j)` it writes `msg( :, :, j ) = `.
!
! Examples
!
! - [test 5](|base|Display/examples/Display_test_5.F90)
!
! See also: [[Display_Mat3_Cmplx32]]

SUBROUTINE Display_Mat3_Cmplx64(Val, msg, unitNo, full, advance)
  !   Define intent of dummy variables
  COMPLEX(DPC), INTENT(IN) :: Val(:, :, :)
  !! double precision complex array to display
  CHARACTER(*), INTENT(IN) :: msg
  !! text written above each matrix
  INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
  !! unit number of the output file; default is `stdout`
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: full
  !! if `.TRUE.`, writes every entry on `stdout`; default is `.FALSE.`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `"YES"` ends the line after each matrix. `"NO"` puts the next output
  !! on the right. `"DOUBLE"` adds an empty line.
  !! Default is the current setting.
#include "./include/Display_Mat3.F90"
END SUBROUTINE Display_Mat3_Cmplx64

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date:  2024-05-17
! summary: Displays a rank 3 array of single precision complex numbers
!
! This routine is a specific procedure of the generic [[Display]].
! It displays `val` as a list of matrices, one for each index of the
! third dimension.
!
! Above each matrix `val(:, :, j)` it writes `msg( :, :, j ) = `.
!
! See also: [[Display_Mat3_Cmplx64]]

SUBROUTINE Display_Mat3_Cmplx32(Val, msg, unitNo, full, advance)
  !   Define intent of dummy variables
  COMPLEX(SPC), INTENT(IN) :: Val(:, :, :)
  !! single precision complex array to display
  CHARACTER(*), INTENT(IN) :: msg
  !! text written above each matrix
  INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
  !! unit number of the output file; default is `stdout`
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: full
  !! if `.TRUE.`, writes every entry on `stdout`; default is `.FALSE.`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `"YES"` ends the line after each matrix. `"NO"` puts the next output
  !! on the right. `"DOUBLE"` adds an empty line.
  !! Default is the current setting.
#include "./include/Display_Mat3.F90"
END SUBROUTINE Display_Mat3_Cmplx32

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Displays a rank 3 array of 64-bit integers
!
! This routine is a specific procedure of the generic [[Display]].
! It displays `val` as a list of matrices, one for each index of the
! third dimension.
!
! Above each matrix `val(:, :, j)` it writes `msg( :, :, j ) = `.
!
! See also: [[Display_Mat3_Int32]]

SUBROUTINE Display_Mat3_Int64(Val, msg, unitNo, full, advance)
  !   Define intent of dummy variables
  INTEGER(INT64), INTENT(IN) :: Val(:, :, :)
  !! 64-bit integer array to display
  CHARACTER(*), INTENT(IN) :: msg
  !! text written above each matrix
  INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
  !! unit number of the output file; default is `stdout`
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: full
  !! if `.TRUE.`, writes every entry on `stdout`; default is `.FALSE.`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `"YES"` ends the line after each matrix. `"NO"` puts the next output
  !! on the right. `"DOUBLE"` adds an empty line.
  !! Default is the current setting.
#include "./include/Display_Mat3.F90"
END SUBROUTINE Display_Mat3_Int64

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Displays a rank 3 array of 32-bit integers
!
! This routine is a specific procedure of the generic [[Display]].
! It displays `val` as a list of matrices, one for each index of the
! third dimension.
!
! Above each matrix `val(:, :, j)` it writes `msg( :, :, j ) = `.
!
! Examples
!
! - [test 5](|base|Display/examples/Display_test_5.F90)
!
! See also: [[Display_Mat3_Int64]]

SUBROUTINE Display_Mat3_Int32(Val, msg, unitNo, full, advance)
  !   Define intent of dummy variables
  INTEGER(INT32), INTENT(IN) :: Val(:, :, :)
  !! 32-bit integer array to display
  CHARACTER(*), INTENT(IN) :: msg
  !! text written above each matrix
  INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
  !! unit number of the output file; default is `stdout`
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: full
  !! if `.TRUE.`, writes every entry on `stdout`; default is `.FALSE.`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `"YES"` ends the line after each matrix. `"NO"` puts the next output
  !! on the right. `"DOUBLE"` adds an empty line.
  !! Default is the current setting.
#include "./include/Display_Mat3.F90"
END SUBROUTINE Display_Mat3_Int32

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Displays a rank 3 array of 16-bit integers
!
! This routine is a specific procedure of the generic [[Display]].
! It displays `val` as a list of matrices, one for each index of the
! third dimension.
!
! Above each matrix `val(:, :, j)` it writes `msg( :, :, j ) = `.
!
! See also: [[Display_Mat3_Int32]]

SUBROUTINE Display_Mat3_Int16(Val, msg, unitNo, full, advance)
  !   Define intent of dummy variables
  INTEGER(INT16), INTENT(IN) :: Val(:, :, :)
  !! 16-bit integer array to display
  CHARACTER(*), INTENT(IN) :: msg
  !! text written above each matrix
  INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
  !! unit number of the output file; default is `stdout`
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: full
  !! if `.TRUE.`, writes every entry on `stdout`; default is `.FALSE.`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `"YES"` ends the line after each matrix. `"NO"` puts the next output
  !! on the right. `"DOUBLE"` adds an empty line.
  !! Default is the current setting.
#include "./include/Display_Mat3.F90"
END SUBROUTINE Display_Mat3_Int16

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Displays a rank 3 array of 8-bit integers
!
! This routine is a specific procedure of the generic [[Display]].
! It displays `val` as a list of matrices, one for each index of the
! third dimension.
!
! Above each matrix `val(:, :, j)` it writes `msg( :, :, j ) = `.
!
! See also: [[Display_Mat3_Int16]]

SUBROUTINE Display_Mat3_Int8(Val, msg, unitNo, full, advance)
  !   Define intent of dummy variables
  INTEGER(INT8), INTENT(IN) :: Val(:, :, :)
  !! 8-bit integer array to display
  CHARACTER(*), INTENT(IN) :: msg
  !! text written above each matrix
  INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
  !! unit number of the output file; default is `stdout`
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: full
  !! if `.TRUE.`, writes every entry on `stdout`; default is `.FALSE.`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `"YES"` ends the line after each matrix. `"NO"` puts the next output
  !! on the right. `"DOUBLE"` adds an empty line.
  !! Default is the current setting.
#include "./include/Display_Mat3.F90"
END SUBROUTINE Display_Mat3_Int8

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: Displays a rank 3 array of logical values
!
! This routine is a specific procedure of the generic [[Display]].
! It displays `val` as a list of matrices, one for each index of the
! third dimension.
!
! Above each matrix `val(:, :, j)` it writes `msg( :, :, j ) = `.
!
! Examples
!
! - [test 11](|base|Display/examples/Display_test_11.F90)
!
! See also: [[Display_Mat2_Bool]], [[Display_Mat4_Bool]]

SUBROUTINE Display_Mat3_Bool(Val, msg, unitNo, full, advance)
  ! Define intent of dummy variables
  LOGICAL(LGT), INTENT(IN) :: Val(:, :, :)
  !! logical array to display
  CHARACTER(*), INTENT(IN) :: msg
  !! text written above each matrix
  INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
  !! unit number of the output file; default is `stdout`
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: full
  !! if `.TRUE.`, writes every entry on `stdout`; default is `.FALSE.`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `"YES"` ends the line after each matrix. `"NO"` puts the next output
  !! on the right. `"DOUBLE"` adds an empty line.
  !! Default is the current setting.
#include "./include/Display_Mat3.F90"
END SUBROUTINE Display_Mat3_Bool

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Displays a rank 4 array of double precision real numbers
!
! This routine is a specific procedure of the generic [[Display]].
! It displays `val` as a list of matrices, one for each pair of indices
! of the third and fourth dimensions.
!
! Above each matrix `val(:, :, j, k)` it writes `msg( :, :, j, k ) = `.
! The index `j` runs faster than `k`.
!
! @note
! On `stdout` and `stderr`, the routine shortens a matrix with more
! than 8 rows or more than 8 columns. It shows the first and last
! 4 rows of a long matrix, and the first and last 4 columns of a
! wide one.
! Set `full` to `.TRUE.` to show every entry.
! Any other unit gets every entry.
! @endnote
!
! Examples
!
! - [test 5](|base|Display/examples/Display_test_5.F90)
!
! See also: [[Display_Mat3_Real64]]

SUBROUTINE Display_Mat4_Real64(Val, msg, unitNo, full, advance)
  ! Define intent of dummy variables
  REAL(REAL64), INTENT(IN) :: Val(:, :, :, :)
  !! double precision real array to display
  CHARACTER(*), INTENT(IN) :: msg
  !! text written above each matrix
  INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
  !! unit number of the output file; default is `stdout`
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: full
  !! if `.TRUE.`, writes every entry on `stdout`; default is `.FALSE.`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `"YES"` ends the line after each matrix. `"NO"` puts the next output
  !! on the right. `"DOUBLE"` adds an empty line.
  !! Default is the current setting.
#include "./include/Display_Mat4.F90"
END SUBROUTINE Display_Mat4_Real64

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Displays a rank 4 array of single precision real numbers
!
! This routine is a specific procedure of the generic [[Display]].
! It displays `val` as a list of matrices, one for each pair of indices
! of the third and fourth dimensions.
!
! Above each matrix `val(:, :, j, k)` it writes `msg( :, :, j, k ) = `.
! The index `j` runs faster than `k`.
!
! @note
! On `stdout` and `stderr`, the routine shortens a matrix with more
! than 8 rows or more than 8 columns. It shows the first and last
! 4 rows of a long matrix, and the first and last 4 columns of a
! wide one.
! Set `full` to `.TRUE.` to show every entry.
! Any other unit gets every entry.
! @endnote
!
! See also: [[Display_Mat4_Real64]]

SUBROUTINE Display_Mat4_Real32(Val, msg, unitNo, full, advance)
  ! Define intent of dummy variables
  REAL(REAL32), INTENT(IN) :: Val(:, :, :, :)
  !! single precision real array to display
  CHARACTER(*), INTENT(IN) :: msg
  !! text written above each matrix
  INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
  !! unit number of the output file; default is `stdout`
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: full
  !! if `.TRUE.`, writes every entry on `stdout`; default is `.FALSE.`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `"YES"` ends the line after each matrix. `"NO"` puts the next output
  !! on the right. `"DOUBLE"` adds an empty line.
  !! Default is the current setting.
#include "./include/Display_Mat4.F90"
END SUBROUTINE Display_Mat4_Real32

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date:   2024-05-17
! summary: Displays a rank 4 array of double precision complex numbers
!
! This routine is a specific procedure of the generic [[Display]].
! It displays `val` as a list of matrices, one for each pair of indices
! of the third and fourth dimensions.
!
! Above each matrix `val(:, :, j, k)` it writes `msg( :, :, j, k ) = `.
! The index `j` runs faster than `k`.
!
! @note
! On `stdout` and `stderr`, the routine shortens a matrix with more
! than 8 rows or more than 8 columns. It shows the first and last
! 4 rows of a long matrix, and the first and last 4 columns of a
! wide one.
! Set `full` to `.TRUE.` to show every entry.
! Any other unit gets every entry.
! @endnote
!
! Examples
!
! - [test 5](|base|Display/examples/Display_test_5.F90)
!
! See also: [[Display_Mat4_Real64]]

SUBROUTINE Display_Mat4_Cmplx64(Val, msg, unitNo, full, advance)
  ! Define intent of dummy variables
  COMPLEX(DPC), INTENT(IN) :: Val(:, :, :, :)
  !! double precision complex array to display
  CHARACTER(*), INTENT(IN) :: msg
  !! text written above each matrix
  INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
  !! unit number of the output file; default is `stdout`
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: full
  !! if `.TRUE.`, writes every entry on `stdout`; default is `.FALSE.`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `"YES"` ends the line after each matrix. `"NO"` puts the next output
  !! on the right. `"DOUBLE"` adds an empty line.
  !! Default is the current setting.
#include "./include/Display_Mat4.F90"
END SUBROUTINE Display_Mat4_Cmplx64

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Displays a rank 4 array of single precision complex numbers
!
! This routine is a specific procedure of the generic [[Display]].
! It displays `val` as a list of matrices, one for each pair of indices
! of the third and fourth dimensions.
!
! Above each matrix `val(:, :, j, k)` it writes `msg( :, :, j, k ) = `.
! The index `j` runs faster than `k`.
!
! @note
! On `stdout` and `stderr`, the routine shortens a matrix with more
! than 8 rows or more than 8 columns. It shows the first and last
! 4 rows of a long matrix, and the first and last 4 columns of a
! wide one.
! Set `full` to `.TRUE.` to show every entry.
! Any other unit gets every entry.
! @endnote
!
! See also: [[Display_Mat4_Cmplx64]]

SUBROUTINE Display_Mat4_Cmplx32(Val, msg, unitNo, full, advance)
  ! Define intent of dummy variables
  COMPLEX(SPC), INTENT(IN) :: Val(:, :, :, :)
  !! single precision complex array to display
  CHARACTER(*), INTENT(IN) :: msg
  !! text written above each matrix
  INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
  !! unit number of the output file; default is `stdout`
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: full
  !! if `.TRUE.`, writes every entry on `stdout`; default is `.FALSE.`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `"YES"` ends the line after each matrix. `"NO"` puts the next output
  !! on the right. `"DOUBLE"` adds an empty line.
  !! Default is the current setting.
#include "./include/Display_Mat4.F90"
END SUBROUTINE Display_Mat4_Cmplx32

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Displays a rank 4 array of 64-bit integers
!
! This routine is a specific procedure of the generic [[Display]].
! It displays `val` as a list of matrices, one for each pair of indices
! of the third and fourth dimensions.
!
! Above each matrix `val(:, :, j, k)` it writes `msg( :, :, j, k ) = `.
! The index `j` runs faster than `k`.
!
! @note
! On `stdout` and `stderr`, the routine shortens a matrix with more
! than 8 rows or more than 8 columns. It shows the first and last
! 4 rows of a long matrix, and the first and last 4 columns of a
! wide one.
! Set `full` to `.TRUE.` to show every entry.
! Any other unit gets every entry.
! @endnote
!
! See also: [[Display_Mat4_Int32]]

SUBROUTINE Display_Mat4_Int64(Val, msg, unitNo, full, advance)
  ! Define intent of dummy variables
  INTEGER(INT64), INTENT(IN) :: Val(:, :, :, :)
  !! 64-bit integer array to display
  CHARACTER(*), INTENT(IN) :: msg
  !! text written above each matrix
  INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
  !! unit number of the output file; default is `stdout`
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: full
  !! if `.TRUE.`, writes every entry on `stdout`; default is `.FALSE.`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `"YES"` ends the line after each matrix. `"NO"` puts the next output
  !! on the right. `"DOUBLE"` adds an empty line.
  !! Default is the current setting.
#include "./include/Display_Mat4.F90"
END SUBROUTINE Display_Mat4_Int64

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Displays a rank 4 array of 32-bit integers
!
! This routine is a specific procedure of the generic [[Display]].
! It displays `val` as a list of matrices, one for each pair of indices
! of the third and fourth dimensions.
!
! Above each matrix `val(:, :, j, k)` it writes `msg( :, :, j, k ) = `.
! The index `j` runs faster than `k`.
!
! @note
! On `stdout` and `stderr`, the routine shortens a matrix with more
! than 8 rows or more than 8 columns. It shows the first and last
! 4 rows of a long matrix, and the first and last 4 columns of a
! wide one.
! Set `full` to `.TRUE.` to show every entry.
! Any other unit gets every entry.
! @endnote
!
! Examples
!
! - [test 5](|base|Display/examples/Display_test_5.F90)
!
! See also: [[Display_Mat4_Int64]]

SUBROUTINE Display_Mat4_Int32(Val, msg, unitNo, full, advance)
  ! Define intent of dummy variables
  INTEGER(INT32), INTENT(IN) :: Val(:, :, :, :)
  !! 32-bit integer array to display
  CHARACTER(*), INTENT(IN) :: msg
  !! text written above each matrix
  INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
  !! unit number of the output file; default is `stdout`
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: full
  !! if `.TRUE.`, writes every entry on `stdout`; default is `.FALSE.`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `"YES"` ends the line after each matrix. `"NO"` puts the next output
  !! on the right. `"DOUBLE"` adds an empty line.
  !! Default is the current setting.
#include "./include/Display_Mat4.F90"
END SUBROUTINE Display_Mat4_Int32

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Displays a rank 4 array of 16-bit integers
!
! This routine is a specific procedure of the generic [[Display]].
! It displays `val` as a list of matrices, one for each pair of indices
! of the third and fourth dimensions.
!
! Above each matrix `val(:, :, j, k)` it writes `msg( :, :, j, k ) = `.
! The index `j` runs faster than `k`.
!
! @note
! On `stdout` and `stderr`, the routine shortens a matrix with more
! than 8 rows or more than 8 columns. It shows the first and last
! 4 rows of a long matrix, and the first and last 4 columns of a
! wide one.
! Set `full` to `.TRUE.` to show every entry.
! Any other unit gets every entry.
! @endnote
!
! See also: [[Display_Mat4_Int32]]

SUBROUTINE Display_Mat4_Int16(Val, msg, unitNo, full, advance)
  ! Define intent of dummy variables
  INTEGER(INT16), INTENT(IN) :: Val(:, :, :, :)
  !! 16-bit integer array to display
  CHARACTER(*), INTENT(IN) :: msg
  !! text written above each matrix
  INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
  !! unit number of the output file; default is `stdout`
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: full
  !! if `.TRUE.`, writes every entry on `stdout`; default is `.FALSE.`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `"YES"` ends the line after each matrix. `"NO"` puts the next output
  !! on the right. `"DOUBLE"` adds an empty line.
  !! Default is the current setting.
#include "./include/Display_Mat4.F90"
END SUBROUTINE Display_Mat4_Int16

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Displays a rank 4 array of 8-bit integers
!
! This routine is a specific procedure of the generic [[Display]].
! It displays `val` as a list of matrices, one for each pair of indices
! of the third and fourth dimensions.
!
! Above each matrix `val(:, :, j, k)` it writes `msg( :, :, j, k ) = `.
! The index `j` runs faster than `k`.
!
! @note
! On `stdout` and `stderr`, the routine shortens a matrix with more
! than 8 rows or more than 8 columns. It shows the first and last
! 4 rows of a long matrix, and the first and last 4 columns of a
! wide one.
! Set `full` to `.TRUE.` to show every entry.
! Any other unit gets every entry.
! @endnote
!
! See also: [[Display_Mat4_Int16]]

SUBROUTINE Display_Mat4_Int8(Val, msg, unitNo, full, advance)
  ! Define intent of dummy variables
  INTEGER(INT8), INTENT(IN) :: Val(:, :, :, :)
  !! 8-bit integer array to display
  CHARACTER(*), INTENT(IN) :: msg
  !! text written above each matrix
  INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
  !! unit number of the output file; default is `stdout`
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: full
  !! if `.TRUE.`, writes every entry on `stdout`; default is `.FALSE.`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `"YES"` ends the line after each matrix. `"NO"` puts the next output
  !! on the right. `"DOUBLE"` adds an empty line.
  !! Default is the current setting.
#include "./include/Display_Mat4.F90"
END SUBROUTINE Display_Mat4_Int8

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: Displays a rank 4 array of logical values
!
! This routine is a specific procedure of the generic [[Display]].
! It displays `val` as a list of matrices, one for each pair of indices
! of the third and fourth dimensions.
!
! Above each matrix `val(:, :, j, k)` it writes `msg( :, :, j, k ) = `.
! The index `j` runs faster than `k`.
!
! @note
! On `stdout` and `stderr`, the routine shortens a matrix with more
! than 8 rows or more than 8 columns. It shows the first and last
! 4 rows of a long matrix, and the first and last 4 columns of a
! wide one.
! Set `full` to `.TRUE.` to show every entry.
! Any other unit gets every entry.
! @endnote
!
! Examples
!
! - [test 11](|base|Display/examples/Display_test_11.F90)
!
! See also: [[Display_Mat2_Bool]], [[Display_Mat3_Bool]]

SUBROUTINE Display_Mat4_Bool(Val, msg, unitNo, full, advance)
  ! Define intent of dummy variables
  LOGICAL(LGT), INTENT(IN) :: Val(:, :, :, :)
  !! logical array to display
  CHARACTER(*), INTENT(IN) :: msg
  !! text written above each matrix
  INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
  !! unit number of the output file; default is `stdout`
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: full
  !! if `.TRUE.`, writes every entry on `stdout`; default is `.FALSE.`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `"YES"` ends the line after each matrix. `"NO"` puts the next output
  !! on the right. `"DOUBLE"` adds an empty line.
  !! Default is the current setting.
#include "./include/Display_Mat4.F90"
END SUBROUTINE Display_Mat4_Bool

!----------------------------------------------------------------------------
!                                                                  TypeLabel
!----------------------------------------------------------------------------

! Each function returns the name of the type and kind of `x`, for
! example `"Real64"`. The value of `x` is not used.

PURE FUNCTION TypeLabel_Real64(x) RESULT(ans)
  REAL(REAL64), INTENT(IN) :: x
  !! value whose type is named
  CHARACTER(:), ALLOCATABLE :: ans
  !! name of the type
  ans = "Real64"
  ! x is used only for its type; this keeps the compiler quiet
  IF (STORAGE_SIZE(x) .LT. 0) ans = ""
END FUNCTION TypeLabel_Real64

PURE FUNCTION TypeLabel_Real32(x) RESULT(ans)
  REAL(REAL32), INTENT(IN) :: x
  !! value whose type is named
  CHARACTER(:), ALLOCATABLE :: ans
  !! name of the type
  ans = "Real32"
  ! x is used only for its type; this keeps the compiler quiet
  IF (STORAGE_SIZE(x) .LT. 0) ans = ""
END FUNCTION TypeLabel_Real32

PURE FUNCTION TypeLabel_Cmplx64(x) RESULT(ans)
  COMPLEX(DPC), INTENT(IN) :: x
  !! value whose type is named
  CHARACTER(:), ALLOCATABLE :: ans
  !! name of the type
  ans = "Cmplx64"
  ! x is used only for its type; this keeps the compiler quiet
  IF (STORAGE_SIZE(x) .LT. 0) ans = ""
END FUNCTION TypeLabel_Cmplx64

PURE FUNCTION TypeLabel_Cmplx32(x) RESULT(ans)
  COMPLEX(SPC), INTENT(IN) :: x
  !! value whose type is named
  CHARACTER(:), ALLOCATABLE :: ans
  !! name of the type
  ans = "Cmplx32"
  ! x is used only for its type; this keeps the compiler quiet
  IF (STORAGE_SIZE(x) .LT. 0) ans = ""
END FUNCTION TypeLabel_Cmplx32

PURE FUNCTION TypeLabel_Int64(x) RESULT(ans)
  INTEGER(INT64), INTENT(IN) :: x
  !! value whose type is named
  CHARACTER(:), ALLOCATABLE :: ans
  !! name of the type
  ans = "Int64"
  ! x is used only for its type; this keeps the compiler quiet
  IF (STORAGE_SIZE(x) .LT. 0) ans = ""
END FUNCTION TypeLabel_Int64

PURE FUNCTION TypeLabel_Int32(x) RESULT(ans)
  INTEGER(INT32), INTENT(IN) :: x
  !! value whose type is named
  CHARACTER(:), ALLOCATABLE :: ans
  !! name of the type
  ans = "Int32"
  ! x is used only for its type; this keeps the compiler quiet
  IF (STORAGE_SIZE(x) .LT. 0) ans = ""
END FUNCTION TypeLabel_Int32

PURE FUNCTION TypeLabel_Int16(x) RESULT(ans)
  INTEGER(INT16), INTENT(IN) :: x
  !! value whose type is named
  CHARACTER(:), ALLOCATABLE :: ans
  !! name of the type
  ans = "Int16"
  ! x is used only for its type; this keeps the compiler quiet
  IF (STORAGE_SIZE(x) .LT. 0) ans = ""
END FUNCTION TypeLabel_Int16

PURE FUNCTION TypeLabel_Int8(x) RESULT(ans)
  INTEGER(INT8), INTENT(IN) :: x
  !! value whose type is named
  CHARACTER(:), ALLOCATABLE :: ans
  !! name of the type
  ans = "Int8"
  ! x is used only for its type; this keeps the compiler quiet
  IF (STORAGE_SIZE(x) .LT. 0) ans = ""
END FUNCTION TypeLabel_Int8

PURE FUNCTION TypeLabel_Logical(x) RESULT(ans)
  LOGICAL(LGT), INTENT(IN) :: x
  !! value whose type is named
  CHARACTER(:), ALLOCATABLE :: ans
  !! name of the type
  ans = "Logical"
  ! x is used only for its type; this keeps the compiler quiet
  IF (STORAGE_SIZE(x) .LT. 0) ans = ""
END FUNCTION TypeLabel_Logical

PURE FUNCTION TypeLabel_Str(x) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: x
  !! value whose type is named
  CHARACTER(:), ALLOCATABLE :: ans
  !! name of the type
  ans = "String"
  ! x is used only for its type; this keeps the compiler quiet
  IF (STORAGE_SIZE(x) .LT. 0) ans = ""
END FUNCTION TypeLabel_Str

!----------------------------------------------------------------------------
!                                                                 ShapeTitle
!----------------------------------------------------------------------------

! Returns `msg` followed by `info`, two blanks apart.
! `info` is for example `"(10x12, Real64)"`.
! If `msg` is blank, returns `info`.

PURE FUNCTION ShapeTitle(msg, info) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: msg
  !! title given by the caller
  CHARACTER(*), INTENT(IN) :: info
  !! shape and type of the value
  CHARACTER(:), ALLOCATABLE :: ans
  !! title with the info at its end
  IF (LEN_TRIM(msg) .EQ. 0) THEN
    ans = info
  ELSE
    ans = TRIM(msg)//"  "//info
  END IF
END FUNCTION ShapeTitle

!----------------------------------------------------------------------------
!                                                                    UseCard
!----------------------------------------------------------------------------

! Returns true if a vector or a matrix on `unitNo` is written as a card.
! The layout of the profile must be `"CARD"`, the unit `stdout` or
! `stderr` with colors on, and the output must advance.
! No item may wait on `unitNo` after `advance="NO"`: the value then goes
! beside that item in the plain layout, with its own title.

FUNCTION UseCard(unitNo, advance) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: unitNo
  !! output unit
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `advance` given by the caller
  LOGICAL(LGT) :: ans
  !! true for a card
  TYPE(DisplaySettings_) :: ds
  CHARACTER(6) :: adv

  ans = .FALSE.
  ds = GetDisplaySettings()
  IF (TRIM(ds%layout) .NE. "CARD") RETURN
  IF ((unitNo .NE. stdout) .AND. (unitNo .NE. stderr)) RETURN
  adv = ds%advance
  IF (PRESENT(advance)) adv = advance
  IF (adv .EQ. "NO" .OR. adv .EQ. "no" .OR. adv .EQ. "No") RETURN
  IF (IsItemWaiting(unitNo)) RETURN
  ans = IsColorEnabled(ds%color, unitNo)
END FUNCTION UseCard

!----------------------------------------------------------------------------
!                                                                  CardRound
!----------------------------------------------------------------------------

! Returns true if the parts of a card have round ends,
! from the setting `shape` of the current profile.

FUNCTION CardRound() RESULT(ans)
  LOGICAL(LGT) :: ans
  !! true for round ends
  TYPE(DisplaySettings_) :: ds
  ds = GetDisplaySettings()
  ans = IsCardRound(ds%shape)
END FUNCTION CardRound

!----------------------------------------------------------------------------
!                                                                   CardName
!----------------------------------------------------------------------------

! Returns `msg` without blanks, `=` and `:` at its ends,
! for example `"a"` for `"a = "`.

PURE FUNCTION CardName(msg) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: msg
  !! title given by the caller
  CHARACTER(:), ALLOCATABLE :: ans
  !! name in the header of a card
  INTEGER(I4B) :: n

  n = LEN_TRIM(msg)
  endLoop: DO WHILE (n .GT. 0)
    IF (INDEX(" =:", msg(n:n)) .EQ. 0) EXIT endLoop
    n = n - 1
  END DO endLoop
  ans = TRIM(ADJUSTL(msg(1:n)))
END FUNCTION CardName

!----------------------------------------------------------------------------
!                                                                    Real2Str
!----------------------------------------------------------------------------

! Returns a short text of `x` for a chip: fixed notation with up to six
! significant digits from 0.1 to 1e6, scientific notation otherwise.

FUNCTION Real2Str(x) RESULT(ans)
  REAL(REAL64), INTENT(IN) :: x
  !! number
  CHARACTER(:), ALLOCATABLE :: ans
  !! text of the number
  CHARACTER(32) :: buf
  INTEGER(I4B) :: n, nd

  IF (x .EQ. 0.0_REAL64) THEN
    ans = "0.0"
    RETURN
  END IF
  IF (ABS(x) .LT. 0.1_REAL64 .OR. ABS(x) .GE. 1.0E6_REAL64) THEN
    WRITE (buf, "(ES12.4)") x
    ans = TRIM(ADJUSTL(buf))
    RETURN
  END IF
  ! Six significant digits, then the zeros at the end are removed
  nd = 5
  IF (ABS(x) .GE. 10.0_REAL64) nd = MAX(1, 5 - INT(LOG10(ABS(x))))
  WRITE (buf, "(F0."//TRIM(Int2Str(nd))//")") x
  n = LEN_TRIM(buf)
  zeroLoop: DO WHILE (n .GT. 1)
    IF (buf(n:n) .NE. "0") EXIT zeroLoop
    n = n - 1
  END DO zeroLoop
  IF (buf(n:n) .EQ. ".") n = n + 1
  ans = TRIM(buf(1:n))
  IF (ans(1:1) .EQ. ".") ans = "0"//ans
  IF (ans(1:2) .EQ. "-.") ans = "-0"//ans(2:)
END FUNCTION Real2Str

!----------------------------------------------------------------------------
!                                                                  RealStats
!----------------------------------------------------------------------------

! Returns the chips of a real vector: the minimum, the maximum, the
! 2-norm, the number of nonzeros and the number of NaN.
! NaN entries are left out of the minimum, maximum and norm.

FUNCTION RealStats(x, round) RESULT(ans)
  REAL(REAL64), INTENT(IN) :: x(:)
  !! entries
  LOGICAL(LGT), INTENT(IN) :: round
  !! true for round ends
  CHARACTER(:), ALLOCATABLE :: ans
  !! chips, two blanks apart
  LOGICAL(LGT) :: ok(SIZE(x))
  INTEGER(I4B) :: nnan, vkind

  ok = .NOT. IEEE_IS_NAN(x)
  nnan = COUNT(.NOT. ok)
  vkind = CARD_CHIP_GOOD
  IF (nnan .GT. 0) vkind = CARD_CHIP_BAD
  ans = ""
  IF (nnan .LT. SIZE(x)) THEN
    ans = GetCardChip("min", Real2Str(MINVAL(x, MASK=ok)), CARD_CHIP_HIGH, &
                      round)//"  "// &
          GetCardChip("max", Real2Str(MAXVAL(x, MASK=ok)), CARD_CHIP_HIGH, &
                      round)//"  "// &
          GetCardChip(UTF8_NORM2, Real2Str(SQRT(SUM(x**2, MASK=ok))), &
                      CARD_CHIP_PLAIN, round)//"  "// &
          GetCardChip("nnz", TRIM(Int2Str(COUNT(ok .AND. &
                                              (x .NE. &
                                               0.0_REAL64))))//" / "// &
                      TRIM(Int2Str(SIZE(x))), CARD_CHIP_PLAIN, round)//"  "
  END IF
  ans = ans//GetCardChip("NaN", TRIM(Int2Str(nnan)), vkind, round)
END FUNCTION RealStats

!----------------------------------------------------------------------------
!                                                                   IntStats
!----------------------------------------------------------------------------

! Returns the chips of an integer vector: the minimum, the maximum and
! the number of nonzeros.

FUNCTION IntStats(x, round) RESULT(ans)
  INTEGER(INT64), INTENT(IN) :: x(:)
  !! entries
  LOGICAL(LGT), INTENT(IN) :: round
  !! true for round ends
  CHARACTER(:), ALLOCATABLE :: ans
  !! chips, two blanks apart
  CHARACTER(24) :: smin, smax

  WRITE (smin, "(I0)") MINVAL(x)
  WRITE (smax, "(I0)") MAXVAL(x)
  ans = GetCardChip("min", TRIM(smin), CARD_CHIP_HIGH, round)//"  "// &
        GetCardChip("max", TRIM(smax), CARD_CHIP_HIGH, round)//"  "// &
        GetCardChip("nnz", TRIM(Int2Str(COUNT(x .NE. 0_INT64)))//" / "// &
                    TRIM(Int2Str(SIZE(x))), CARD_CHIP_PLAIN, round)
END FUNCTION IntStats

!----------------------------------------------------------------------------
!                                                                  CardStats
!----------------------------------------------------------------------------

! Each function returns the chips with a summary of the entries `x`.
! Real vectors get the minimum, maximum, 2-norm, nonzeros and NaN.
! Integer vectors get the minimum, maximum and nonzeros. Complex
! vectors get the nonzeros, logical vectors the number of true
! entries. Strings get no chips.

FUNCTION CardStats_Real64(x, round) RESULT(ans)
  REAL(REAL64), INTENT(IN) :: x(:)
  !! entries
  LOGICAL(LGT), INTENT(IN) :: round
  !! true for round ends
  CHARACTER(:), ALLOCATABLE :: ans
  !! chips
  ans = RealStats(x, round)
END FUNCTION CardStats_Real64

FUNCTION CardStats_Real32(x, round) RESULT(ans)
  REAL(REAL32), INTENT(IN) :: x(:)
  !! entries
  LOGICAL(LGT), INTENT(IN) :: round
  !! true for round ends
  CHARACTER(:), ALLOCATABLE :: ans
  !! chips
  ans = RealStats(REAL(x, REAL64), round)
END FUNCTION CardStats_Real32

FUNCTION CardStats_Cmplx64(x, round) RESULT(ans)
  COMPLEX(DPC), INTENT(IN) :: x(:)
  !! entries
  LOGICAL(LGT), INTENT(IN) :: round
  !! true for round ends
  CHARACTER(:), ALLOCATABLE :: ans
  !! chips
  ans = GetCardChip("nnz", TRIM(Int2Str(COUNT(x .NE. (0.0_DPC, 0.0_DPC)))) &
                    //" / "//TRIM(Int2Str(SIZE(x))), CARD_CHIP_PLAIN, round)
END FUNCTION CardStats_Cmplx64

FUNCTION CardStats_Cmplx32(x, round) RESULT(ans)
  COMPLEX(SPC), INTENT(IN) :: x(:)
  !! entries
  LOGICAL(LGT), INTENT(IN) :: round
  !! true for round ends
  CHARACTER(:), ALLOCATABLE :: ans
  !! chips
  ans = GetCardChip("nnz", TRIM(Int2Str(COUNT(x .NE. (0.0_SPC, 0.0_SPC)))) &
                    //" / "//TRIM(Int2Str(SIZE(x))), CARD_CHIP_PLAIN, round)
END FUNCTION CardStats_Cmplx32

FUNCTION CardStats_Int64(x, round) RESULT(ans)
  INTEGER(INT64), INTENT(IN) :: x(:)
  !! entries
  LOGICAL(LGT), INTENT(IN) :: round
  !! true for round ends
  CHARACTER(:), ALLOCATABLE :: ans
  !! chips
  ans = IntStats(x, round)
END FUNCTION CardStats_Int64

FUNCTION CardStats_Int32(x, round) RESULT(ans)
  INTEGER(INT32), INTENT(IN) :: x(:)
  !! entries
  LOGICAL(LGT), INTENT(IN) :: round
  !! true for round ends
  CHARACTER(:), ALLOCATABLE :: ans
  !! chips
  ans = IntStats(INT(x, INT64), round)
END FUNCTION CardStats_Int32

FUNCTION CardStats_Int16(x, round) RESULT(ans)
  INTEGER(INT16), INTENT(IN) :: x(:)
  !! entries
  LOGICAL(LGT), INTENT(IN) :: round
  !! true for round ends
  CHARACTER(:), ALLOCATABLE :: ans
  !! chips
  ans = IntStats(INT(x, INT64), round)
END FUNCTION CardStats_Int16

FUNCTION CardStats_Int8(x, round) RESULT(ans)
  INTEGER(INT8), INTENT(IN) :: x(:)
  !! entries
  LOGICAL(LGT), INTENT(IN) :: round
  !! true for round ends
  CHARACTER(:), ALLOCATABLE :: ans
  !! chips
  ans = IntStats(INT(x, INT64), round)
END FUNCTION CardStats_Int8

FUNCTION CardStats_Logical(x, round) RESULT(ans)
  LOGICAL(LGT), INTENT(IN) :: x(:)
  !! entries
  LOGICAL(LGT), INTENT(IN) :: round
  !! true for round ends
  CHARACTER(:), ALLOCATABLE :: ans
  !! chips
  ans = GetCardChip("true", TRIM(Int2Str(COUNT(x)))//" / "// &
                    TRIM(Int2Str(SIZE(x))), CARD_CHIP_PLAIN, round)
END FUNCTION CardStats_Logical

FUNCTION CardStats_Str(x, round) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: x(:)
  !! entries
  LOGICAL(LGT), INTENT(IN) :: round
  !! true for round ends
  CHARACTER(:), ALLOCATABLE :: ans
  !! chips: none
  ans = ""
  ! x and round are not used; this keeps the compiler quiet
  IF (SIZE(x) .LT. 0 .AND. round) ans = " "
END FUNCTION CardStats_Str

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Converts an integer to a string without leading blanks
!
! This function writes `I` as left-adjusted text.
! The result has 15 characters, with blanks at the end.
! Use `TRIM` to remove them. A longer number does not fit.
!
! Returns:
!   ans : CHARACTER(15) - the integer as text

FUNCTION Int2Str(I) RESULT(ans)
  ! Define intent of dummy arguments
  INTEGER(I4B), INTENT(IN) :: I
  !! integer to convert
  CHARACTER(15) :: ans
  !! text form of `I`
  ! Define internal variables
  CHARACTER(15) :: Str
  WRITE (Str, "(I15)") I
  ans = TRIM(ADJUSTL(Str))
END FUNCTION Int2Str

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Writes blank lines
!
! This subroutine writes `NOL` blank lines on the unit `unitNo`.
! If `unitNo` is absent, it writes on `stdout`.
! If `NOL` is absent, it writes one blank line.
! If `NOL` is zero or negative, it writes nothing.
! Each blank line is empty: it holds no characters.
!
! Examples
!
! - [test 1](|base|Display/examples/BlankLines_test_1.F90)
! - [test 2](|base|Display/examples/BlankLines_test_2.F90)

SUBROUTINE BlankLines(unitNo, NOL)
  ! INTENT OF DUMMY VARIABLES
  INTEGER(I4B), INTENT(IN), OPTIONAL :: NOL, unitNo
  !! `NOL` is the number of blank lines.
  !! Default is 1.
  !! `unitNo` is the unit number of the output file; default is `stdout`.
  ! Define internal variables
  INTEGER(I4B) :: M, I, unit

  M = 1
  IF (PRESENT(NOL)) M = NOL

  unit = stdout
  IF (PRESENT(unitNo)) unit = unitNo

  DO I = 1, M
    WRITE (unit, "(A)") ""
  END DO
END SUBROUTINE BlankLines

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Writes a line of 80 dashes
!
! This subroutine writes one line of 80 `-` characters.
! If `unitNo` is absent, it writes on `stdout`.
!
! Examples
!
! - [test 1](|base|Display/examples/DashLine_test_1.F90)
!
! See also: [[DotLine]], [[EqualLine]]

SUBROUTINE DashLine(unitNo)
  ! INTENT OF DUMMY VARIABLES
  INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
  !! unit number of the output file; default is `stdout`

  IF (PRESENT(unitNo)) THEN
    WRITE (unitNo, "(A)") dash
  ELSE
    WRITE (stdout, "(A)") dash
  END IF
END SUBROUTINE DashLine

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Writes a line of 80 dots
!
! This subroutine writes one line of 80 `.` characters.
! If `unitNo` is absent, it writes on `stdout`.
!
! Examples
!
! - [test 1](|base|Display/examples/DotLine_test_1.F90)
!
! See also: [[DashLine]], [[EqualLine]]

SUBROUTINE DotLine(unitNo)
  ! INTENT OF DUMMY VARIABLES
  INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
  !! unit number of the output file; default is `stdout`

  IF (PRESENT(unitNo)) THEN
    WRITE (unitNo, "(A)") dot
  ELSE
    WRITE (stdout, "(A)") dot
  END IF

END SUBROUTINE DotLine

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Writes a line of 80 equal signs
!
! This subroutine writes one line of 80 `=` characters.
! If `unitNo` is absent, it writes on `stdout`.
! `DashLine` and `DotLine` write lines of the same length.
!
! Examples
!
! - [test 1](|base|Display/examples/EqualLine_test_1.F90)
!
! See also: [[DashLine]], [[DotLine]]

SUBROUTINE EqualLine(unitNo)
  ! INTENT OF DUMMY VARIABLES
  INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
  !! unit number of the output file; default is `stdout`

  IF (PRESENT(unitNo)) THEN
    WRITE (unitNo, "(A)") equal
  ELSE
    WRITE (stdout, "(A)") equal
  END IF

END SUBROUTINE EqualLine

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-21
! summary: Writes the current date and time
!
! This subroutine writes one line with the current date and time.
! The line looks like `26 November 2026  3:07:45.123 PM`.
! The time uses a 12 hour clock and shows milliseconds.
! The hour after midnight is shown as 12, for example `12:30:00.000 AM`.
! At exactly 12:00:00 it shows `Noon` instead of `PM`.
! At exactly 00:00:00 it shows `Midnight` instead of `AM`.
!
! By default the line goes to `stdout`. Use `unitNo` to write it to
! another unit. Use `values` to write a given time instead of the
! current time.
!
! Examples
!
! - [test 1](|base|Display/examples/TIMESTAMP_test_1.F90)
! - [test 2](|base|Display/examples/TIMESTAMP_test_2.F90)

SUBROUTINE TIMESTAMP(unitNo, values)
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
  !! unit number of the output file; default is `stdout`
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: values(8)
  !! date and time in the layout of `values` of `DATE_AND_TIME`;
  !! default is the current date and time
  ! Internal variables
  CHARACTER(8) :: ampm
  INTEGER(I4B) :: d
  INTEGER(I4B) :: h
  INTEGER(I4B) :: m
  INTEGER(I4B) :: mm
  CHARACTER(9), PARAMETER, DIMENSION(12) :: month = (/ &
                                            'January  ', 'February ', &
                                            'March    ', 'April    ', &
                                            'May      ', 'June     ', &
                                            'July     ', 'August   ', &
                                            'September', 'October  ', &
                                            'November ', 'December '/)
  INTEGER(I4B) :: n
  INTEGER(I4B) :: s
  INTEGER(I4B) :: vals(8)
  INTEGER(I4B) :: y
  INTEGER(I4B) :: iunit

  IF (PRESENT(values)) THEN
    vals = values
  ELSE
    CALL DATE_AND_TIME(values=vals)
  END IF
  iunit = stdout
  IF (PRESENT(unitNo)) iunit = unitNo

  y = vals(1)
  m = vals(2)
  d = vals(3)
  h = vals(5)
  n = vals(6)
  s = vals(7)
  mm = vals(8)

  ! Hours 0 to 11 are AM, 12 to 23 are PM
  ampm = MERGE('AM', 'PM', H .LT. 12)
  IF (N .EQ. 0 .AND. S .EQ. 0) THEN
    IF (H .EQ. 0) ampm = 'Midnight'
    IF (H .EQ. 12) ampm = 'Noon'
  END IF
  ! Hours 0 and 12 show 12, hour 13 shows 1
  h = MOD(h + 11, 12) + 1

  WRITE (iunit, '(8x, i2,1x,a,1x,i4,2x,i2,a1,i2.2,a1,i2.2,a1,i3.3,1x,a)') &
    d, TRIM(month(m)), y, h, ':', n, ':', s, '.', mm, TRIM(ampm)

END SUBROUTINE TIMESTAMP

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE Display_Method
