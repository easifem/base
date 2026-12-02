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
USE ErrorHandling, ONLY: Errormsg

USE GlobalData, ONLY: I4B, LGT, stderr

USE String_Class, ONLY: String

USE BaseType, ONLY: BaseContinuity_, &
                    H1_, &
                    HCURL_, &
                    HDIV_, &
                    DG_

USE StringUtility, ONLY: UpperCase

IMPLICIT NONE

PRIVATE

PUBLIC :: ASSIGNMENT(=)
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
! The routine reads only the first two characters of `name`, in any
! letter case.
! They must be one of the following.
!
! - `H1` gives `H1_`.
! - `HD` gives `HDiv_`.
! - `HC` gives `HCurl_`.
! - `DG` gives `DG_`.
!
! The caller owns the pointer and must deallocate it.
!
! @warning
! If the first two characters match no case, the routine prints an
! error message and stops the program.
! `name` must have at least two characters.
! @endwarning
!
! Examples
!
! - [test 1](|base|BaseContinuity/examples/BaseContinuityPointer_FromString_test_1.F90)
!
! See also: [[BaseContinuity_FromString]], [[BaseContinuity_ToString]]

FUNCTION BaseContinuityPointer_FromString(name) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: name
  !! name of the continuity type: "H1", "HDiv", "HCurl" or "DG"
  CLASS(BaseContinuity_), POINTER :: ans
  !! pointer to the new object
  !!
  CHARACTER(len=2) :: astr

  astr = UpperCase(name(1:2))

  SELECT CASE (astr)
  CASE ("H1")
    ALLOCATE (H1_ :: ans)

  CASE ("HD")
    ALLOCATE (HDiv_ :: ans)

  CASE ("HC")
    ALLOCATE (HCurl_ :: ans)

  CASE ("DG")
    ALLOCATE (DG_ :: ans)

  CASE DEFAULT
    CALL ErrorMsg(msg="NO CASE FOUND for given name="//astr, &
                  routine="BaseContinuityPointer_FromString()", &
                  line=__LINE__, unitno=stderr, file=__FILE__)
    STOP
  END SELECT
END FUNCTION BaseContinuityPointer_FromString

!----------------------------------------------------------------------------
!                                                 BaseContinuity_Copy
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-08-09
! summary:  Copies a continuity object, `obj1 = obj2`
!
! Makes `obj1` an object of the same type as `obj2`.
! The type can be `H1_`, `HDiv_`, `HCurl_` or `DG_`.
! If `obj1` is already allocated, the routine deallocates it first.
!
! @warning
! If `obj2` has none of these types, the routine prints an error
! message and stops the program.
! @endwarning
!
! Examples
!
! - [test 1](|base|BaseContinuity/examples/Assignment_test_1.F90)
!
! See also: [[BaseContinuity_FromString]]

SUBROUTINE BaseContinuity_Copy(obj1, obj2)
  CLASS(BaseContinuity_), ALLOCATABLE, INTENT(INOUT) :: obj1
  !! the copy; on return it has the dynamic type of `obj2`
  CLASS(BaseContinuity_), INTENT(IN) :: obj2
  !! the object to copy

  IF (ALLOCATED(obj1)) THEN
    DEALLOCATE (obj1)
  END IF

  SELECT TYPE (obj2)
  CLASS IS (H1_)
    ALLOCATE (H1_ :: obj1)

  CLASS IS (HDiv_)
    ALLOCATE (HDiv_ :: obj1)

  CLASS IS (HCurl_)
    ALLOCATE (HCurl_ :: obj1)

  CLASS IS (DG_)
    ALLOCATE (DG_ :: obj1)

  CLASS DEFAULT
    CALL ErrorMsg(msg="NO CASE FOUND for type of obj2", &
                  routine="BaseContinuity_Copy()", line=__LINE__, &
                  unitno=stderr, file=__FILE__)
    STOP

  END SELECT
END SUBROUTINE BaseContinuity_Copy

!----------------------------------------------------------------------------
!                                                 BaseContinuity_toString
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-08-09
! summary:  Returns the name of a continuity type as a string
!
! Returns "H1", "HDiv", "HCurl" or "DG", according to the type of `obj`.
!
! If `isUpper` is true, it returns "HDIV" and "HCURL" instead of "HDiv"
! and "HCurl".
! "H1" and "DG" are always upper case.
!
! @warning
! If `obj` has none of these types, the routine prints an error
! message and stops the program.
! @endwarning
!
! Returns:
!   ans : String - name of the continuity type
!
! Examples
!
! - [test 1](|base|BaseContinuity/examples/BaseContinuity_ToString_test_1.F90)
!
! See also: [[BaseContinuity_FromString]]

FUNCTION BaseContinuity_ToString(obj, isUpper) RESULT(ans)
  CLASS(BaseContinuity_), INTENT(IN) :: obj
  !! continuity object
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isUpper
  !! if true, the name is in upper case; default is false
  TYPE(String) :: ans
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

    CALL ErrorMsg(msg="NO CASE FOUND for type of obj", &
                  routine="BaseContinuity_toString()", &
                  line=__LINE__, unitno=stderr, file=__FILE__)
    STOP
  END SELECT
END FUNCTION BaseContinuity_ToString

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
! The routine reads only the first two characters of `name`, in any
! letter case.
! They must be one of the following.
!
! - `H1` gives `H1_`.
! - `HD` gives `HDiv_`.
! - `HC` gives `HCurl_`.
! - `DG` gives `DG_`.
!
! @warning
! If the first two characters match no case, the routine prints an
! error message and stops the program.
! `name` must have at least two characters.
! @endwarning
!
! Examples
!
! - [test 1](|base|BaseContinuity/examples/BaseContinuity_FromString_test_1.F90)
!
! See also: [[BaseContinuityPointer_FromString]],
! [[BaseContinuity_ToString]]

SUBROUTINE BaseContinuity_FromString(obj, name)
  CLASS(BaseContinuity_), ALLOCATABLE, INTENT(INOUT) :: obj
  !! the new object
  CHARACTER(*), INTENT(IN) :: name
  !! name of the continuity type: "H1", "HDiv", "HCurl" or "DG"

  CHARACTER(len=2) :: ans

  ans = UpperCase(name(1:2))

  IF (ALLOCATED(obj)) DEALLOCATE (obj)

  SELECT CASE (ans)

  CASE ("H1")
    ALLOCATE (H1_ :: obj)

  CASE ("HD")
    ALLOCATE (HDiv_ :: obj)

  CASE ("HC")
    ALLOCATE (HCurl_ :: obj)

  CASE ("DG")
    ALLOCATE (DG_ :: obj)

  CASE DEFAULT
    CALL ErrorMsg(msg="NO CASE FOUND for given name="//TRIM(name), &
                  routine="BaseContinuity_fromString()", &
                  line=__LINE__, unitno=stderr, file=__FILE__)
    STOP
  END SELECT
END SUBROUTINE BaseContinuity_FromString

END MODULE BaseContinuity_Method
