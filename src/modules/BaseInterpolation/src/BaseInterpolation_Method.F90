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

MODULE BaseInterpolation_Method
USE BaseType, ONLY: BaseInterpolation_
USE BaseType, ONLY: HermitInterpolation_
USE BaseType, ONLY: HierarchyInterpolation_
USE BaseType, ONLY: ip => TypeQuadratureOpt
USE BaseType, ONLY: LagrangeInterpolation_
USE BaseType, ONLY: OrthogonalInterpolation_
USE BaseType, ONLY: poly => TypePolynomialOpt
USE BaseType, ONLY: SerendipityInterpolation_
USE Display_Method, ONLY: Tostring
USE ErrorHandling, ONLY: Errormsg
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: stderr
USE String_Class, ONLY: String
USE StringUtility, ONLY: UpperCase
IMPLICIT NONE
PRIVATE

PUBLIC :: ASSIGNMENT(=)
PUBLIC :: BaseInterpolation_ToInteger
PUBLIC :: BaseInterpolation_FromInteger
PUBLIC :: BaseInterpolation_FromString
PUBLIC :: BaseInterpolationPointer_FromString
PUBLIC :: BaseInterpolation_ToString
PUBLIC :: BaseInterpolation_ToChar

PUBLIC :: BaseType_ToChar
PUBLIC :: BaseType_ToInteger

PUBLIC :: InterpolationPoint_ToChar
PUBLIC :: InterpolationPoint_ToString
PUBLIC :: InterpolationPoint_ToInteger

INTERFACE ASSIGNMENT(=)
  MODULE PROCEDURE BaseInterpolation_Copy
END INTERFACE

CONTAINS

!----------------------------------------------------------------------------
!                                       BaseInterpolationPointer_FromString
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-18
! summary: Returns a pointer to a new interpolation object chosen by name
!
! Allocates a child of `BaseInterpolation_` and returns a pointer to it.
! The first four characters of `name` select the child type.
! The match ignores case.
!
! | First four characters | Type allocated |
! |---|---|
! | `LAGR` | `LagrangeInterpolation_` |
! | `SERE` | `SerendipityInterpolation_` |
! | `HERM` | `HermitInterpolation_` |
! | `HIER` or `HEIR` | `HierarchyInterpolation_` |
! | `ORTH` | `OrthogonalInterpolation_` |
!
! @note
! The routine ignores leading blanks in `name`.
! A name with fewer than four characters matches no case.
! @endnote
!
! @warning
! For any other name, the routine prints an error message and stops
! the program with `ERROR STOP`.
! The message goes to `stderr`, and the exit status is not zero.
! @endwarning
!
! The caller owns the returned pointer and must deallocate it.
!
! Examples
!
! - [test 1](|base|BaseInterpolation/examples/BaseInterpolationPointer_FromString_test_1.F90)
! - [test 2](|base|BaseInterpolation/examples/BaseInterpolationPointer_FromString_test_2.F90)
!
! See also: [[BaseInterpolation_FromString]]

FUNCTION BaseInterpolationPointer_FromString(name) RESULT(Ans)
  CHARACTER(*), INTENT(IN) :: name
  !! name of the interpolation type, for example `"Lagrange"`
  CLASS(BaseInterpolation_), POINTER :: ans
  !! pointer to the new interpolation object

  CHARACTER(LEN=4) :: astr

  ! the assignment pads a short name with blanks
  astr = ADJUSTL(name)
  astr = UpperCase(astr)

  SELECT CASE (astr)

  CASE ("LAGR")
    ALLOCATE (LagrangeInterpolation_ :: ans)

  CASE ("SERE")
    ALLOCATE (SerendipityInterpolation_ :: ans)

  CASE ("HERM")
    ALLOCATE (HermitInterpolation_ :: ans)

  CASE ("HIER", "HEIR")
    ALLOCATE (HierarchyInterpolation_ :: ans)

  CASE ("ORTH")
    ALLOCATE (OrthogonalInterpolation_ :: ans)

  CASE DEFAULT
    CALL ErrorMsg(msg="NO CASE FOUND for type of name="//astr, &
                  routine="BaseInterpolationPointer_FromString()", &
                  unitno=stderr, line=__LINE__, file=__FILE__)
    ERROR STOP
  END SELECT

END FUNCTION BaseInterpolationPointer_FromString

!----------------------------------------------------------------------------
!                                                 BaseInterpolation_Copy
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-08-09
! summary:  Copies one interpolation object into another
!
! Defines `obj1 = obj2` for `BaseInterpolation_` objects.
! The routine first copies `obj2` into a local object.
! Then it moves the copy into `obj1`.
! The old value of `obj1`, if any, is deallocated.
! On return, `obj1` has the dynamic type and the values of `obj2`.
! The self-assignment `obj = obj` keeps the dynamic type of `obj`.
!
! Examples
!
! - [test 1](|base|BaseInterpolation/examples/Assignment_test_1.F90)
! - [test 2](|base|BaseInterpolation/examples/Assignment_test_2.F90)

SUBROUTINE BaseInterpolation_Copy(obj1, obj2)
  CLASS(BaseInterpolation_), ALLOCATABLE, INTENT(INOUT) :: obj1
  !! destination, allocated on return
  CLASS(BaseInterpolation_), INTENT(IN) :: obj2
  !! source object

  ! internal variables
  CLASS(BaseInterpolation_), ALLOCATABLE :: temp

  ! Copy into temp first, so that obj1 = obj1 keeps its dynamic type
  ALLOCATE (temp, source=obj2)
  CALL MOVE_ALLOC(from=temp, to=obj1)

END SUBROUTINE BaseInterpolation_Copy

!----------------------------------------------------------------------------
!                                                BaseInterpolation_toInteger
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-08-09
! summary:  Returns the integer code of an interpolation object
!
! Returns the code of the dynamic type of `obj`.
! The codes are the components of `TypePolynomialOpt`: `lagrange`,
! `serendipity`, `hermit`, `hierarchical` and `orthogonal`.
!
! @warning
! For any other type, the routine prints an error message and stops
! the program with `ERROR STOP`.
! The message goes to `stderr`, and the exit status is not zero.
! @endwarning
!
! Returns:
!   ans : INTEGER(I4B) - integer code of the interpolation type
!
! Examples
!
! - [test 1](|base|BaseInterpolation/examples/BaseInterpolation_ToInteger_test_1.F90)
!
! See also: [[BaseInterpolation_FromInteger]]

FUNCTION BaseInterpolation_ToInteger(obj) RESULT(ans)
  CLASS(BaseInterpolation_), INTENT(IN) :: obj
  !! interpolation object
  INTEGER(I4B) :: ans
  !! integer code of the interpolation type

  SELECT TYPE (obj)
  CLASS IS (LagrangeInterpolation_)
    ans = poly%lagrange

  CLASS IS (SerendipityInterpolation_)
    ans = poly%serendipity

  CLASS IS (HermitInterpolation_)
    ans = poly%hermit

  CLASS IS (HierarchyInterpolation_)
    ans = poly%hierarchical

  CLASS IS (OrthogonalInterpolation_)
    ans = poly%orthogonal

  CLASS DEFAULT
    CALL ErrorMsg(msg="No case found for the dynamic type of obj", &
                  routine="BaseInterpolation_ToInteger()", &
                  line=__LINE__, unitno=stderr, file=__FILE__)

    ERROR STOP

  END SELECT
END FUNCTION BaseInterpolation_ToInteger

!----------------------------------------------------------------------------
!                                                         BaseType_ToInteger
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-08-19
! summary:  Returns the integer code of a polynomial type name
!
! Converts a name into a component of `TypePolynomialOpt`.
! The routine reads the first four characters of `name` and ignores case.
!
! | First four characters | Code |
! |---|---|
! | `MONO` | `monomial` |
! | `LAGR` | `lagrange` |
! | `SERE` | `serendipity` |
! | `HERM` | `hermit` |
! | `HIER` or `HEIR` | `hierarchical` |
! | `ORTH` | `orthogonal` |
! | `LEGE` | `legendre` |
! | `JACO` | `jacobi` |
! | `ULTR` | `ultraspherical` |
! | `CHEB` | `chebyshev` |
! | `LOBA` | `lobatto` |
! | `UNSC` | `unscaledLobatto` |
!
! @note
! The routine ignores leading blanks in `name`.
! A name with fewer than four characters matches no case.
! @endnote
!
! @warning
! For any other name, the routine prints an error message and stops
! the program with `ERROR STOP`.
! The message goes to `stderr`, and the exit status is not zero.
! @endwarning
!
! Returns:
!   ans : INTEGER(I4B) - integer code of the polynomial type
!
! Examples
!
! - [test 1](|base|BaseInterpolation/examples/BaseType_ToInteger_test_1.F90)
! - [test 2](|base|BaseInterpolation/examples/BaseType_ToInteger_test_2.F90)
! - [test 3](|base|BaseInterpolation/examples/BaseType_ToInteger_test_3.F90)
!
! See also: [[BaseType_ToChar]]

FUNCTION BaseType_ToInteger(name) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: name
  !! name of the polynomial type, for example `"Legendre"`
  INTEGER(I4B) :: ans
  !! integer code of the polynomial type

  CHARACTER(4) :: astr

  ! the assignment pads a short name with blanks
  astr = ADJUSTL(name)
  astr = UpperCase(astr)

  SELECT CASE (astr)
  CASE ("MONO")
    ans = poly%monomial

  CASE ("LAGR")
    ans = poly%lagrange

  CASE ("SERE")
    ans = poly%serendipity

  CASE ("HERM")
    ans = poly%hermit

  CASE ("HIER", "HEIR")
    ans = poly%hierarchical

  CASE ("ORTH")
    ans = poly%orthogonal

  CASE ("LEGE")
    ans = poly%legendre

  CASE ("JACO")
    ans = poly%jacobi

  CASE ("ULTR")
    ans = poly%ultraspherical

  CASE ("CHEB")
    ans = poly%chebyshev

  CASE ("LOBA")
    ans = poly%lobatto

  CASE ("UNSC")
    ans = poly%unscaledLobatto

  CASE DEFAULT
    CALL ErrorMsg(msg="NO CASE FOUND for name: "//astr, &
                  routine="BaseType_ToInteger()", &
                  line=__LINE__, unitno=stderr, file=__FILE__)
    ERROR STOP

  END SELECT
END FUNCTION BaseType_ToInteger

!----------------------------------------------------------------------------
!                                             InterpolationPoint_ToInteger
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-08-09
! summary:  Returns the integer code of an interpolation point name
!
! Converts a point name into a component of `TypeQuadratureOpt`.
! The match uses the whole name and ignores case.
!
! The valid names are `Center` and `Equidistance`.
! The other valid names combine a family with a variant.
! The families are `Gauss`, `GaussLegendre`, `GaussChebyshev`,
! `GaussJacobi` and `GaussUltraspherical`.
! The variants are none, `Lobatto`, `Radau`, `RadauLeft` and
! `RadauRight`.
! Examples are `GaussLobatto` and `GaussLegendreRadauLeft`.
!
! The names of the triangle points are also valid: `ChenBabuska`,
! `Hesthaven`, `Fekete`, `BlythPozLegendre`, `BlythPozChebyshev`,
! `IsaacLegendre` and `IsaacChebyshev`.
! The old spelling `Feket` gives the same code as `Fekete`.
!
! @note
! An unknown name does not stop the program.
! The routine prints an error message to `stderr` and returns `-1`.
! The caller must check the result.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B) - integer code of the point type, or -1
!
! Examples
!
! - [test 1](|base|BaseInterpolation/examples/InterpolationPoint_ToInteger_test_1.F90)
! - [test 2](|base|BaseInterpolation/examples/InterpolationPoint_ToInteger_test_2.F90)
! - [test 3](|base|BaseInterpolation/examples/InterpolationPoint_ToInteger_test_3.F90)
! - [test 4](|base|BaseInterpolation/examples/InterpolationPoint_ToInteger_test_4.F90)
!
! See also: [[InterpolationPoint_ToChar]]

FUNCTION InterpolationPoint_ToInteger(name) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: name
  !! name of the interpolation point type, for example `"GaussLegendre"`
  INTEGER(I4B) :: ans
  !! integer code of the point type, `-1` if the name is unknown

  CHARACTER(:), ALLOCATABLE :: astr

  astr = UpperCase(name)

  SELECT CASE (astr)

  CASE ("CENTER")
    ans = ip%Center

  CASE ("EQUIDISTANCE")
    ans = ip%Equidistance

  CASE ("GAUSS")
    ans = ip%Gauss

  CASE ("GAUSSLOBATTO")
    ans = ip%GaussLobatto

  CASE ("GAUSSRADAU")
    ans = ip%GaussRadau

  CASE ("GAUSSRADAULEFT")
    ans = ip%GaussRadauLeft

  CASE ("GAUSSRADAURIGHT")
    ans = ip%GaussRadauRight

  CASE ("GAUSSLEGENDRE")
    ans = ip%GaussLegendre

  CASE ("GAUSSLEGENDRELOBATTO")
    ans = ip%GaussLegendreLobatto

  CASE ("GAUSSLEGENDRERADAU")
    ans = ip%GaussLegendreRadau

  CASE ("GAUSSLEGENDRERADAULEFT")
    ans = ip%GaussLegendreRadauLeft

  CASE ("GAUSSLEGENDRERADAURIGHT")
    ans = ip%GaussLegendreRadauRight

  CASE ("GAUSSCHEBYSHEV")
    ans = ip%GaussChebyshev

  CASE ("GAUSSCHEBYSHEVLOBATTO")
    ans = ip%GaussChebyshevLobatto

  CASE ("GAUSSCHEBYSHEVRADAU")
    ans = ip%GaussChebyshevRadau

  CASE ("GAUSSCHEBYSHEVRADAULEFT")
    ans = ip%GaussChebyshevRadauLeft

  CASE ("GAUSSCHEBYSHEVRADAURIGHT")
    ans = ip%GaussChebyshevRadauRight

  CASE ("GAUSSJACOBI")
    ans = ip%GaussJacobi

  CASE ("GAUSSJACOBILOBATTO")
    ans = ip%GaussJacobiLobatto

  CASE ("GAUSSJACOBIRADAU")
    ans = ip%GaussJacobiRadau

  CASE ("GAUSSJACOBIRADAULEFT")
    ans = ip%GaussJacobiRadauLeft

  CASE ("GAUSSJACOBIRADAURIGHT")
    ans = ip%GaussJacobiRadauRight

  CASE ("GAUSSULTRASPHERICAL")
    ans = ip%GaussUltraspherical

  CASE ("GAUSSULTRASPHERICALLOBATTO")
    ans = ip%GaussUltrasphericalLobatto

  CASE ("GAUSSULTRASPHERICALRADAU")
    ans = ip%GaussUltrasphericalRadau

  CASE ("GAUSSULTRASPHERICALRADAULEFT")
    ans = ip%GaussUltrasphericalRadauLeft

  CASE ("GAUSSULTRASPHERICALRADAURIGHT")
    ans = ip%GaussUltrasphericalRadauRight

  CASE ("CHENBABUSKA")
    ans = ip%ChenBabuska

  CASE ("HESTHAVEN")
    ans = ip%Hesthaven

  CASE ("FEKETE", "FEKET")
    ans = ip%Feket

  CASE ("BLYTHPOZLEGENDRE")
    ans = ip%BlythPozLegendre

  CASE ("BLYTHPOZCHEBYSHEV")
    ans = ip%BlythPozChebyshev

  CASE ("ISAACLEGENDRE")
    ans = ip%IsaacLegendre

  CASE ("ISAACCHEBYSHEV")
    ans = ip%IsaacChebyshev

  CASE DEFAULT

    ans = -1_I4B
    CALL Errormsg(msg="No case found for interpolation point name = " &
                  //name, &
                  routine="InterpolationPoint_ToInteger()", &
                  file=__FILE__, line=__LINE__, unitno=stderr)
  END SELECT

END FUNCTION InterpolationPoint_ToInteger

!----------------------------------------------------------------------------
!                                             BaseInterpolation_fromInteger
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-08-09
! summary:  Allocates an interpolation object from an integer code
!
! Allocates `obj` with the type that matches the code `name`.
! The valid codes are the components `lagrange`, `serendipity`,
! `hermit`, `orthogonal` and `hierarchical` of `TypePolynomialOpt`.
! The routine deallocates `obj` on entry.
!
! @warning
! For any other code, the routine prints an error message and stops
! the program with `ERROR STOP`.
! The message goes to `stderr`, and the exit status is not zero.
! @endwarning
!
! Examples
!
! - [test 1](|base|BaseInterpolation/examples/BaseInterpolation_FromInteger_test_1.F90)
!
! See also: [[BaseInterpolation_ToInteger]]

SUBROUTINE BaseInterpolation_FromInteger(obj, name)
  CLASS(BaseInterpolation_), ALLOCATABLE, INTENT(OUT) :: obj
  !! interpolation object, allocated on return
  INTEGER(I4B), INTENT(IN) :: name
  !! integer code of the interpolation type

  SELECT CASE (name)
  CASE (poly%lagrange)
    ALLOCATE (LagrangeInterpolation_ :: obj)

  CASE (poly%serendipity)
    ALLOCATE (SerendipityInterpolation_ :: obj)

  CASE (poly%hermit)
    ALLOCATE (HermitInterpolation_ :: obj)

  CASE (poly%orthogonal)
    ALLOCATE (OrthogonalInterpolation_ :: obj)

  CASE (poly%hierarchical)
    ALLOCATE (HierarchyInterpolation_ :: obj)

  CASE DEFAULT
    CALL ErrorMsg(msg="NO CASE FOUND for given name="//tostring(name), &
                  routine="BaseInterpolation_FromInteger()", &
                  line=__LINE__, unitno=stderr, file=__FILE__)
    ERROR STOP
  END SELECT

END SUBROUTINE BaseInterpolation_FromInteger

!----------------------------------------------------------------------------
!                                               BaseInterpolation_FromString
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-08-09
! summary:  Allocates an interpolation object from a type name
!
! Allocates `obj` as a child of `BaseInterpolation_`.
! If `obj` is already allocated, the routine deallocates it first.
! The first four characters of `name` select the child type.
! The match ignores case.
!
! | First four characters | Type allocated |
! |---|---|
! | `LAGR` | `LagrangeInterpolation_` |
! | `SERE` | `SerendipityInterpolation_` |
! | `HERM` | `HermitInterpolation_` |
! | `HIER` or `HEIR` | `HierarchyInterpolation_` |
! | `ORTH` | `OrthogonalInterpolation_` |
!
! @note
! The routine ignores leading blanks in `name`.
! A name with fewer than four characters matches no case.
! @endnote
!
! @warning
! For any other name, the routine prints an error message and stops
! the program with `ERROR STOP`.
! The message goes to `stderr`, and the exit status is not zero.
! @endwarning
!
! Examples
!
! - [test 1](|base|BaseInterpolation/examples/BaseInterpolation_FromString_test_1.F90)
! - [test 2](|base|BaseInterpolation/examples/BaseInterpolation_FromString_test_2.F90)
!
! See also: [[BaseInterpolationPointer_FromString]]

SUBROUTINE BaseInterpolation_FromString(obj, name)
  CLASS(BaseInterpolation_), ALLOCATABLE, INTENT(INOUT) :: obj
  !! interpolation object to allocate
  CHARACTER(*), INTENT(IN) :: name
  !! name of the interpolation type, for example `"Lagrange"`

  CHARACTER(4) :: ans

  ! the assignment pads a short name with blanks
  ans = ADJUSTL(name)
  ans = UpperCase(ans)

  IF (ALLOCATED(obj)) DEALLOCATE (obj)

  SELECT CASE (ans)

  CASE ("LAGR")
    ALLOCATE (LagrangeInterpolation_ :: obj)

  CASE ("SERE")
    ALLOCATE (SerendipityInterpolation_ :: obj)

  CASE ("HERM")
    ALLOCATE (HermitInterpolation_ :: obj)

  CASE ("HIER", "HEIR")
    ALLOCATE (HierarchyInterpolation_ :: obj)

  CASE ("ORTH")
    ALLOCATE (OrthogonalInterpolation_ :: obj)

  CASE DEFAULT
    CALL ErrorMsg(msg="NO CASE FOUND for type of name="//name, &
                  routine="BaseInterpolation_FromString()", &
                  line=__LINE__, unitno=stderr, file=__FILE__)
    ERROR STOP
  END SELECT

END SUBROUTINE BaseInterpolation_FromString

!----------------------------------------------------------------------------
!                                                 BaseInterpolation_ToString
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-08-09
! summary:  Returns the type name of an interpolation object as a string
!
! Returns the name of the dynamic type of `obj` as a `String` object.
! The name is in mixed case, such as `"LagrangeInterpolation"`.
! If `isUpper` is true, the name is in upper case.
!
! @warning
! For an unknown type, the routine prints an error message and stops
! the program with `ERROR STOP`.
! The message goes to `stderr`, and the exit status is not zero.
! @endwarning
!
! Returns:
!   ans : TYPE(String) - type name of `obj`
!
! Examples
!
! - [test 1](|base|BaseInterpolation/examples/BaseInterpolation_ToString_test_1.F90)
!
! See also: [[BaseInterpolation_ToChar]]

FUNCTION BaseInterpolation_ToString(obj, isUpper) RESULT(ans)
  CLASS(BaseInterpolation_), INTENT(IN) :: obj
  !! interpolation object
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isUpper
  !! if true, the name is in upper case; default is `.FALSE.`
  TYPE(String) :: ans
  !! type name of `obj`
  ans = BaseInterpolation_ToChar(obj=obj, isUpper=isUpper)
END FUNCTION BaseInterpolation_ToString

!----------------------------------------------------------------------------
!                                                   BaseInterpolation_ToChar
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-08-19
! summary:  Returns the type name of an interpolation object as characters
!
! Returns the name of the dynamic type of `obj`.
! The name is in mixed case, such as `"LagrangeInterpolation"`.
! If `isUpper` is true, the name is in upper case.
!
! The known types are `LagrangeInterpolation_`,
! `SerendipityInterpolation_`, `HermitInterpolation_`,
! `HierarchyInterpolation_` and `OrthogonalInterpolation_`.
! The name has no trailing underscore.
!
! @warning
! For any other type, the routine prints an error message and stops
! the program with `ERROR STOP`.
! The message goes to `stderr`, and the exit status is not zero.
! @endwarning
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - type name of `obj`
!
! Examples
!
! - [test 1](|base|BaseInterpolation/examples/BaseInterpolation_ToChar_test_1.F90)
!
! See also: [[BaseInterpolation_ToString]],
! [[BaseInterpolation_ToInteger]]

FUNCTION BaseInterpolation_ToChar(obj, isUpper) RESULT(ans)
  CLASS(BaseInterpolation_), INTENT(IN) :: obj
  !! interpolation object
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isUpper
  !! if true, the name is in upper case; default is `.FALSE.`
  CHARACTER(:), ALLOCATABLE :: ans
  !! type name of `obj`

  ! internal variables
  LOGICAL(LGT) :: isUpper0

  isUpper0 = .FALSE.
  IF (PRESENT(isUpper)) isUpper0 = isUpper

  SELECT TYPE (obj)
  CLASS IS (LagrangeInterpolation_)
    IF (isUpper0) THEN
      ans = "LAGRANGEINTERPOLATION"
    ELSE
      ans = "LagrangeInterpolation"
    END IF

  CLASS IS (SerendipityInterpolation_)
    IF (isUpper0) THEN
      ans = "SERENDIPITYINTERPOLATION"
    ELSE
      ans = "SerendipityInterpolation"
    END IF

  CLASS IS (HermitInterpolation_)
    IF (isUpper0) THEN
      ans = "HERMITINTERPOLATION"
    ELSE
      ans = "HermitInterpolation"
    END IF

  CLASS IS (HierarchyInterpolation_)
    IF (isUpper0) THEN
      ans = "HIERARCHYINTERPOLATION"
    ELSE
      ans = "HierarchyInterpolation"
    END IF

  CLASS IS (OrthogonalInterpolation_)
    IF (isUpper0) THEN
      ans = "ORTHOGONALINTERPOLATION"
    ELSE
      ans = "OrthogonalInterpolation"
    END IF

  CLASS DEFAULT
    ans = ""
    CALL ErrorMsg(msg="No case found for the dynamic type of obj", &
                  routine="BaseInterpolation_ToChar()", &
                  line=__LINE__, unitno=stderr, file=__FILE__)
    ERROR STOP
  END SELECT

END FUNCTION BaseInterpolation_ToChar

!----------------------------------------------------------------------------
!                                                           BaseType_ToChar
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-08-19
! summary:  Returns the name of a polynomial type as characters
!
! Converts an integer code of `TypePolynomialOpt` into its name.
! The name is in mixed case, such as `"LagrangeInterpolation"`.
! If `isUpper` is true, the name is in upper case.
!
! | Code | Name |
! |---|---|
! | `poly%monomial` | `Monomial` |
! | `poly%lagrange` | `LagrangeInterpolation` |
! | `poly%serendipity` | `SerendipityInterpolation` |
! | `poly%hermit` | `HermitInterpolation` |
! | `poly%hierarchical` | `HierarchyInterpolation` |
! | `poly%orthogonal` | `OrthogonalInterpolation` |
! | `poly%legendre` | `LegendreInterpolation` |
! | `poly%jacobi` | `JacobiInterpolation` |
! | `poly%ultraspherical` | `UltrasphericalInterpolation` |
! | `poly%chebyshev` | `ChebyshevInterpolation` |
! | `poly%lobatto` | `LobattoInterpolation` |
! | `poly%unscaledLobatto` | `UnscaledLobattoInterpolation` |
!
! @warning
! For an unknown code, the routine prints an error message and stops
! the program with `ERROR STOP`.
! The message goes to `stderr`, and the exit status is not zero.
! @endwarning
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - name of the polynomial type
!
! Examples
!
! - [test 1](|base|BaseInterpolation/examples/BaseType_ToChar_test_1.F90)
! - [test 2](|base|BaseInterpolation/examples/BaseType_ToChar_test_2.F90)
!
! See also: [[BaseType_ToInteger]]

FUNCTION BaseType_ToChar(name, isUpper) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: name
  !! integer code of the polynomial type, for example `poly%lagrange`
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isUpper
  !! if true, the name is in upper case; default is `.FALSE.`
  CHARACTER(:), ALLOCATABLE :: ans
  !! name of the polynomial type

  ! internal variable
  LOGICAL(LGT) :: isUpper0

  isUpper0 = .FALSE.
  IF (PRESENT(isUpper)) isUpper0 = isUpper

  SELECT CASE (name)
  CASE (poly%monomial)
    IF (isUpper0) THEN
      ans = "MONOMIAL"
    ELSE
      ans = "Monomial"
    END IF

  CASE (poly%lagrange)
    IF (isUpper0) THEN
      ans = "LAGRANGEINTERPOLATION"
    ELSE
      ans = "LagrangeInterpolation"
    END IF

  CASE (poly%serendipity)
    IF (isUpper0) THEN
      ans = "SERENDIPITYINTERPOLATION"
    ELSE
      ans = "SerendipityInterpolation"
    END IF

  CASE (poly%hermit)
    IF (isUpper0) THEN
      ans = "HERMITINTERPOLATION"
    ELSE
      ans = "HermitInterpolation"
    END IF

  CASE (poly%hierarchical)
    IF (isUpper0) THEN
      ans = "HIERARCHYINTERPOLATION"
    ELSE
      ans = "HierarchyInterpolation"
    END IF

  CASE (poly%orthogonal)
    IF (isUpper0) THEN
      ans = "ORTHOGONALINTERPOLATION"
    ELSE
      ans = "OrthogonalInterpolation"
    END IF

  CASE (poly%legendre)
    IF (isUpper0) THEN
      ans = "LEGENDREINTERPOLATION"
    ELSE
      ans = "LegendreInterpolation"
    END IF

  CASE (poly%jacobi)
    IF (isUpper0) THEN
      ans = "JACOBIINTERPOLATION"
    ELSE
      ans = "JacobiInterpolation"
    END IF

  CASE (poly%ultraspherical)
    IF (isUpper0) THEN
      ans = "ULTRASPHERICALINTERPOLATION"
    ELSE
      ans = "UltrasphericalInterpolation"
    END IF

  CASE (poly%chebyshev)
    IF (isUpper0) THEN
      ans = "CHEBYSHEVINTERPOLATION"
    ELSE
      ans = "ChebyshevInterpolation"
    END IF

  CASE (poly%lobatto)
    IF (isUpper0) THEN
      ans = "LOBATTOINTERPOLATION"
    ELSE
      ans = "LobattoInterpolation"
    END IF

  CASE (poly%unscaledLobatto)
    IF (isUpper0) THEN
      ans = "UNSCALEDLOBATTOINTERPOLATION"
    ELSE
      ans = "UnscaledLobattoInterpolation"
    END IF

  CASE DEFAULT
    CALL ErrorMsg(msg="No Case Found For name "//tostring(name), &
                  routine="BaseType_ToChar()", &
                  line=__LINE__, unitno=stderr, file=__FILE__)
    ERROR STOP
  END SELECT

END FUNCTION BaseType_ToChar

!----------------------------------------------------------------------------
!                                                 InterpolationPoint_ToString
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2025-07-24
! summary:  Returns the name of an interpolation point type as a string
!
! Converts an integer code of `TypeInterpolationOpt` into its name.
! The result is a `String` object.
! The name is in mixed case, such as `"GaussLegendre"`.
! If `isUpper` is true, the name is in upper case.
!
! @note
! For an unknown code, the routine prints an error message and returns
! an empty string.
! @endnote
!
! Returns:
!   ans : TYPE(String) - name of the interpolation point type
!
! Examples
!
! - [test 1](|base|BaseInterpolation/examples/InterpolationPoint_ToString_test_1.F90)
!
! See also: [[InterpolationPoint_ToChar]],
! [[InterpolationPoint_ToInteger]]

FUNCTION InterpolationPoint_ToString(name, isUpper) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: name
  !! integer code of the interpolation point type, for example
  !! `ip%GaussLegendre`
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isUpper
  !! if true, the name is in upper case; default is `.FALSE.`
  TYPE(String) :: ans
  !! name of the interpolation point type
  ans = InterpolationPoint_ToChar(name=name, isUpper=isUpper)
END FUNCTION InterpolationPoint_ToString

!----------------------------------------------------------------------------
!                                                   InterpolationPoint_ToChar
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2025-07-24
! summary:  Returns the name of an interpolation point type as characters
!
! Converts an integer code of `TypeInterpolationOpt` into its name.
! The name is in mixed case, such as `"GaussLegendreRadauLeft"`.
! If `isUpper` is true, the name is in upper case.
!
! The routine knows `Center`, `Equidistance` and the Gauss families
! `Gauss`, `GaussLegendre`, `GaussChebyshev`, `GaussJacobi` and
! `GaussUltraspherical`. Each family has the variants plain, `Lobatto`,
! `Radau`, `RadauLeft` and `RadauRight`. `Center` and `Equidistance`
! have no variants.
!
! The routine also knows the triangle points `ChenBabuska`,
! `Hesthaven`, `Fekete`, `BlythPozLegendre`, `BlythPozChebyshev`,
! `IsaacLegendre` and `IsaacChebyshev`.
!
! @note
! For an unknown code, the routine prints an error message and returns
! an empty string. It does not stop the program.
! @endnote
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - name of the interpolation point type
!
! Examples
!
! - [test 1](|base|BaseInterpolation/examples/InterpolationPoint_ToChar_test_1.F90)
! - [test 2](|base|BaseInterpolation/examples/InterpolationPoint_ToChar_test_2.F90)
! - [test 3](|base|BaseInterpolation/examples/InterpolationPoint_ToChar_test_3.F90)
!
! See also: [[InterpolationPoint_ToString]],
! [[InterpolationPoint_ToInteger]]

FUNCTION InterpolationPoint_ToChar(name, isUpper) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: name
  !! integer code of the interpolation point type, for example
  !! `ip%GaussLegendre`
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isUpper
  !! if true, the name is in upper case; default is `.FALSE.`
  CHARACTER(:), ALLOCATABLE :: ans
  !! name of the interpolation point type

  ! internal varibles
  LOGICAL(LGT) :: isUpper0

  isUpper0 = .FALSE.
  IF (PRESENT(isUpper)) isUpper0 = isUpper

  SELECT CASE (name)
  CASE (ip%Center)
    IF (isUpper0) THEN
      ans = "CENTER"
    ELSE
      ans = "Center"
    END IF

  CASE (ip%equidistance)
    IF (isUpper0) THEN
      ans = "EQUIDISTANCE"
    ELSE
      ans = "Equidistance"
    END IF

  CASE (ip%Gauss)
    IF (isUpper0) THEN
      ans = "GAUSS"
    ELSE
      ans = "Gauss"
    END IF

  CASE (ip%GaussLobatto)
    IF (isUpper0) THEN
      ans = "GAUSSLOBATTO"
    ELSE
      ans = "GaussLobatto"
    END IF

  CASE (ip%GaussRadau)
    IF (isUpper0) THEN
      ans = "GAUSSRADAU"
    ELSE
      ans = "GaussRadau"
    END IF

  CASE (ip%GaussRadauLeft)
    IF (isUpper0) THEN
      ans = "GAUSSRADAULEFT"
    ELSE
      ans = "GaussRadauLeft"
    END IF

  CASE (ip%GaussRadauRight)
    IF (isUpper0) THEN
      ans = "GAUSSRADAURIGHT"
    ELSE
      ans = "GaussRadauRight"
    END IF

  CASE (ip%GaussLegendre)
    IF (isUpper0) THEN
      ans = "GAUSSLEGENDRE"
    ELSE
      ans = "GaussLegendre"
    END IF

  CASE (ip%GaussLegendreLobatto)
    IF (isUpper0) THEN
      ans = "GAUSSLEGENDRELOBATTO"
    ELSE
      ans = "GaussLegendreLobatto"
    END IF

  CASE (ip%GaussLegendreRadau)
    IF (isUpper0) THEN
      ans = "GAUSSLEGENDRERADAU"
    ELSE
      ans = "GaussLegendreRadau"
    END IF

  CASE (ip%GaussLegendreRadauLeft)
    IF (isUpper0) THEN
      ans = "GAUSSLEGENDRERADAULEFT"
    ELSE
      ans = "GaussLegendreRadauLeft"
    END IF

  CASE (ip%GaussLegendreRadauRight)
    IF (isUpper0) THEN
      ans = "GAUSSLEGENDRERADAURIGHT"
    ELSE
      ans = "GaussLegendreRadauRight"
    END IF

  CASE (ip%GaussChebyshev)
    IF (isUpper0) THEN
      ans = "GAUSSCHEBYSHEV"
    ELSE
      ans = "GaussChebyshev"
    END IF

  CASE (ip%GaussChebyshevLobatto)
    IF (isUpper0) THEN
      ans = "GAUSSCHEBYSHEVLOBATTO"
    ELSE
      ans = "GaussChebyshevLobatto"
    END IF

  CASE (ip%GaussChebyshevRadau)
    IF (isUpper0) THEN
      ans = "GAUSSCHEBYSHEVRADAU"
    ELSE
      ans = "GaussChebyshevRadau"
    END IF

  CASE (ip%GaussChebyshevRadauLeft)
    IF (isUpper0) THEN
      ans = "GAUSSCHEBYSHEVRADAULEFT"
    ELSE
      ans = "GaussChebyshevRadauLeft"
    END IF

  CASE (ip%GaussChebyshevRadauRight)
    IF (isUpper0) THEN
      ans = "GAUSSCHEBYSHEVRADAURIGHT"
    ELSE
      ans = "GaussChebyshevRadauRight"
    END IF

  CASE (ip%GaussJacobi)
    IF (isUpper0) THEN
      ans = "GAUSSJACOBI"
    ELSE
      ans = "GaussJacobi"
    END IF

  CASE (ip%GaussJacobiLobatto)
    IF (isUpper0) THEN
      ans = "GAUSSJACOBILOBATTO"
    ELSE
      ans = "GaussJacobiLobatto"
    END IF

  CASE (ip%GaussJacobiRadau)
    IF (isUpper0) THEN
      ans = "GAUSSJACOBIRADAU"
    ELSE
      ans = "GaussJacobiRadau"
    END IF

  CASE (ip%GaussJacobiRadauLeft)
    IF (isUpper0) THEN
      ans = "GAUSSJACOBIRADAULEFT"
    ELSE
      ans = "GaussJacobiRadauLeft"
    END IF

  CASE (ip%GaussJacobiRadauRight)
    IF (isUpper0) THEN
      ans = "GAUSSJACOBIRADAURIGHT"
    ELSE
      ans = "GaussJacobiRadauRight"
    END IF

  CASE (ip%GaussUltraspherical)
    IF (isUpper0) THEN
      ans = "GAUSSULTRASPHERICAL"
    ELSE
      ans = "GaussUltraspherical"
    END IF

  CASE (ip%GaussUltrasphericalLobatto)
    IF (isUpper0) THEN
      ans = "GAUSSULTRASPHERICALLOBATTO"
    ELSE
      ans = "GaussUltrasphericalLobatto"
    END IF

  CASE (ip%GaussUltrasphericalRadau)
    IF (isUpper0) THEN
      ans = "GAUSSULTRASPHERICALRADAU"
    ELSE
      ans = "GaussUltrasphericalRadau"
    END IF

  CASE (ip%GaussUltrasphericalRadauLeft)
    IF (isUpper0) THEN
      ans = "GAUSSULTRASPHERICALRADAULEFT"
    ELSE
      ans = "GaussUltrasphericalRadauLeft"
    END IF

  CASE (ip%GaussUltrasphericalRadauRight)
    IF (isUpper0) THEN
      ans = "GAUSSULTRASPHERICALRADAURIGHT"
    ELSE
      ans = "GaussUltrasphericalRadauRight"
    END IF

  CASE (ip%ChenBabuska)
    IF (isUpper0) THEN
      ans = "CHENBABUSKA"
    ELSE
      ans = "ChenBabuska"
    END IF

  CASE (ip%Hesthaven)
    IF (isUpper0) THEN
      ans = "HESTHAVEN"
    ELSE
      ans = "Hesthaven"
    END IF

  CASE (ip%Feket)
    IF (isUpper0) THEN
      ans = "FEKETE"
    ELSE
      ans = "Fekete"
    END IF

  CASE (ip%BlythPozLegendre)
    IF (isUpper0) THEN
      ans = "BLYTHPOZLEGENDRE"
    ELSE
      ans = "BlythPozLegendre"
    END IF

  CASE (ip%BlythPozChebyshev)
    IF (isUpper0) THEN
      ans = "BLYTHPOZCHEBYSHEV"
    ELSE
      ans = "BlythPozChebyshev"
    END IF

  CASE (ip%IsaacLegendre)
    IF (isUpper0) THEN
      ans = "ISAACLEGENDRE"
    ELSE
      ans = "IsaacLegendre"
    END IF

  CASE (ip%IsaacChebyshev)
    IF (isUpper0) THEN
      ans = "ISAACCHEBYSHEV"
    ELSE
      ans = "IsaacChebyshev"
    END IF

  CASE DEFAULT
    CALL Errormsg(msg="No case found for interpolation point code = " &
                  //Tostring(name), &
                  routine="InterpolationPoint_ToChar()", &
                  file=__FILE__, line=__LINE__, unitno=stderr)
    ans = ""
  END SELECT

END FUNCTION InterpolationPoint_ToChar

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE BaseInterpolation_Method
