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
!

MODULE BaseContinuity_Method
USE BaseType, ONLY: BaseContinuity_
USE BaseType, ONLY: DG_
USE BaseType, ONLY: H1_
USE BaseType, ONLY: HCURL_
USE BaseType, ONLY: HDIV_
USE ErrorHandling, ONLY: ErrorMsg
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: stderr
USE String_Class, ONLY: String
USE StringUtility, ONLY: UpperCase

IMPLICIT NONE

PRIVATE

PUBLIC :: ASSIGNMENT(=)
PUBLIC :: BaseContinuity_ToChar
PUBLIC :: BaseContinuity_ToString
PUBLIC :: BaseContinuity_FromString
PUBLIC :: BaseContinuityPointer_FromString

INTERFACE ASSIGNMENT(=)
  MODULE PROCEDURE BaseContinuity_Copy
END INTERFACE

CONTAINS

!----------------------------------------------------------------------------
!                                       BaseContinuityPointer_FromString
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-30
! summary: Returns a pointer to a new continuity object from its name
!
! Allocates a new object of the type named by `name` and returns a
! pointer to it.
! The result has the dynamic type `H1_`, `HDiv_`, `HCurl_` or `DG_`.
!
! The routine skips leading and trailing blanks in `name`.
! The letter case does not matter.
! The whole name must be one of the following.
!
! - `H1` gives `H1_`.
! - `HDiv` gives `HDiv_`.
! - `HCurl` gives `HCurl_`.
! - `DG` gives `DG_`.
!
! The caller owns the pointer and must deallocate it.
!
! @warning
! If `name` matches no case, the routine prints an error message to
! `stderr`.
! Then it stops the program with `ERROR STOP`, so the exit status is
! not zero.
! Abbreviations such as `HD` and misspelled names such as `HDxyz`
! match no case.
! @endwarning
!
! Examples
!
! - [test 1](|base|BaseContinuity/examples/BaseContinuityPointer_FromString_test_1.F90)
! - [test 2](|base|BaseContinuity/examples/BaseContinuityPointer_FromString_test_2.F90)
!
! See also: [[BaseContinuity_FromString]], [[BaseContinuity_ToString]]

FUNCTION BaseContinuityPointer_FromString(name) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: name
  !! name of the continuity type: "H1", "HDiv", "HCurl" or "DG"
  CLASS(BaseContinuity_), POINTER :: ans
  !! pointer to the new object

  ! internal variables
  CHARACTER(:), ALLOCATABLE :: astr

  ! Compare the whole name, without leading and trailing blanks
  astr = UpperCase(TRIM(ADJUSTL(name)))

  SELECT CASE (astr)
  CASE ("H1")
    ALLOCATE (H1_ :: ans)

  CASE ("HDIV")
    ALLOCATE (HDiv_ :: ans)

  CASE ("HCURL")
    ALLOCATE (HCurl_ :: ans)

  CASE ("DG")
    ALLOCATE (DG_ :: ans)

  CASE DEFAULT
    CALL ErrorMsg(msg="NO CASE FOUND for given name="//astr, &
                  routine="BaseContinuityPointer_FromString()", &
                  line=__LINE__, unitno=stderr, file=__FILE__)
    ERROR STOP
  END SELECT
END FUNCTION BaseContinuityPointer_FromString

!----------------------------------------------------------------------------
!                                                 BaseContinuity_Copy
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-08-09
! summary:  Copies a continuity object, `obj1 = obj2`
!
! Makes `obj1` a copy of `obj2`, with the same dynamic type.
! The type is usually `H1_`, `HDiv_`, `HCurl_` or `DG_`.
! Any old value of `obj1` is replaced.
!
! The routine copies `obj2` into a temporary first.
! Then it moves the temporary into `obj1`.
! So the self-assignment `obj = obj` keeps the type of `obj`.
!
! Examples
!
! - [test 1](|base|BaseContinuity/examples/Assignment_test_1.F90)
! - [test 2](|base|BaseContinuity/examples/Assignment_test_2.F90)
!
! See also: [[BaseContinuity_FromString]]

SUBROUTINE BaseContinuity_Copy(obj1, obj2)
  CLASS(BaseContinuity_), ALLOCATABLE, INTENT(INOUT) :: obj1
  !! the copy; on return it has the dynamic type of `obj2`
  CLASS(BaseContinuity_), INTENT(IN) :: obj2
  !! the object to copy

  ! internal variables
  CLASS(BaseContinuity_), ALLOCATABLE :: temp

  ! Copy obj2 before obj1 is touched, so obj1 = obj1 is safe
  ALLOCATE (temp, SOURCE=obj2)
  CALL MOVE_ALLOC(temp, obj1)
END SUBROUTINE BaseContinuity_Copy

!----------------------------------------------------------------------------
!                                                 BaseContinuity_toString
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-08-09
! summary:  Returns the name of a continuity type as a string
!
! Returns "H1", "HDiv", "HCurl" or "DG", according to the type of `obj`.
! It returns the result of [[BaseContinuity_ToChar]] as a `String`.
!
! If `isUpper` is true, it returns "HDIV" and "HCURL" instead of "HDiv"
! and "HCurl".
! "H1" and "DG" are always upper case.
!
! @warning
! If `obj` has none of these types, the routine prints an error
! message to `stderr`.
! Then it stops the program with `ERROR STOP`, so the exit status is
! not zero.
! @endwarning
!
! Returns:
!   ans : String - name of the continuity type
!
! Examples
!
! - [test 1](|base|BaseContinuity/examples/BaseContinuity_ToString_test_1.F90)
!
! See also: [[BaseContinuity_ToChar]], [[BaseContinuity_FromString]]

FUNCTION BaseContinuity_ToString(obj, isUpper) RESULT(ans)
  CLASS(BaseContinuity_), INTENT(IN) :: obj
  !! continuity object
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isUpper
  !! if true, the name is in upper case; default is false
  TYPE(String) :: ans
  !! name of the continuity type

  ans = BaseContinuity_ToChar(obj=obj, isUpper=isUpper)
END FUNCTION BaseContinuity_ToString

!----------------------------------------------------------------------------
!                                                     BaseContinuity_ToChar
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2026-12-05
! summary:  Returns the name of a continuity type as characters
!
! Returns "H1", "HDiv", "HCurl" or "DG", according to the type of `obj`.
! The name has no trailing underscore.
! It is a name that [[BaseContinuity_FromString]] accepts.
!
! If `isUpper` is true, it returns "HDIV" and "HCURL" instead of "HDiv"
! and "HCurl".
! "H1" and "DG" are always upper case.
!
! @warning
! If `obj` has none of these types, the routine prints an error
! message to `stderr`.
! Then it stops the program with `ERROR STOP`, so the exit status is
! not zero.
! @endwarning
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - name of the continuity type
!
! Examples
!
! - [test 1](|base|BaseContinuity/examples/BaseContinuity_ToChar_test_1.F90)
!
! See also: [[BaseContinuity_ToString]], [[BaseContinuity_FromString]]

FUNCTION BaseContinuity_ToChar(obj, isUpper) RESULT(ans)
  CLASS(BaseContinuity_), INTENT(IN) :: obj
  !! continuity object
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isUpper
  !! if true, the name is in upper case; default is false
  CHARACTER(:), ALLOCATABLE :: ans
  !! name of the continuity type

  ! internal variables
  LOGICAL(LGT) :: isUpper0

  isUpper0 = .FALSE.
  IF (PRESENT(isUpper)) isUpper0 = isUpper

  SELECT TYPE (obj)
  CLASS IS (H1_)
    ans = "H1"

  CLASS IS (HCurl_)
    IF (isUpper0) THEN
      ans = "HCURL"
    ELSE
      ans = "HCurl"
    END IF

  CLASS IS (HDiv_)
    IF (isUpper0) THEN
      ans = "HDIV"
    ELSE
      ans = "HDiv"
    END IF

  CLASS IS (DG_)
    ans = "DG"

  CLASS DEFAULT
    ans = ""
    CALL ErrorMsg(msg="NO CASE FOUND for type of obj", &
                  routine="BaseContinuity_ToChar()", &
                  line=__LINE__, unitno=stderr, file=__FILE__)
    ERROR STOP
  END SELECT
END FUNCTION BaseContinuity_ToChar

!----------------------------------------------------------------------------
!                                                 BaseContinuity_fromString
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-08-09
! summary:  Allocates a continuity object from its name
!
! Allocates `obj` with the type named by `name`.
! If `obj` is already allocated, the routine deallocates it first.
!
! The routine skips leading and trailing blanks in `name`.
! The letter case does not matter.
! The whole name must be one of the following.
!
! - `H1` gives `H1_`.
! - `HDiv` gives `HDiv_`.
! - `HCurl` gives `HCurl_`.
! - `DG` gives `DG_`.
!
! @warning
! If `name` matches no case, the routine prints an error message to
! `stderr`.
! Then it stops the program with `ERROR STOP`, so the exit status is
! not zero.
! Abbreviations such as `HD` and misspelled names such as `HDxyz`
! match no case.
! @endwarning
!
! Examples
!
! - [test 1](|base|BaseContinuity/examples/BaseContinuity_FromString_test_1.F90)
! - [test 2](|base|BaseContinuity/examples/BaseContinuity_FromString_test_2.F90)
!
! See also: [[BaseContinuityPointer_FromString]],
! [[BaseContinuity_ToString]]

SUBROUTINE BaseContinuity_FromString(obj, name)
  CLASS(BaseContinuity_), ALLOCATABLE, INTENT(INOUT) :: obj
  !! the new object
  CHARACTER(*), INTENT(IN) :: name
  !! name of the continuity type: "H1", "HDiv", "HCurl" or "DG"

  ! internal variables
  CHARACTER(:), ALLOCATABLE :: ans

  ! Compare the whole name, without leading and trailing blanks
  ans = UpperCase(TRIM(ADJUSTL(name)))

  IF (ALLOCATED(obj)) DEALLOCATE (obj)

  SELECT CASE (ans)

  CASE ("H1")
    ALLOCATE (H1_ :: obj)

  CASE ("HDIV")
    ALLOCATE (HDiv_ :: obj)

  CASE ("HCURL")
    ALLOCATE (HCurl_ :: obj)

  CASE ("DG")
    ALLOCATE (DG_ :: obj)

  CASE DEFAULT
    CALL ErrorMsg(msg="NO CASE FOUND for given name="//TRIM(name), &
                  routine="BaseContinuity_fromString()", &
                  line=__LINE__, unitno=stderr, file=__FILE__)
    ERROR STOP
  END SELECT
END SUBROUTINE BaseContinuity_FromString

END MODULE BaseContinuity_Method
