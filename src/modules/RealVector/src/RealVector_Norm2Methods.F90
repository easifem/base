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

MODULE RealVector_Norm2Methods
USE BaseType, ONLY: DOF_
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B

IMPLICIT NONE
PRIVATE

PUBLIC :: Norm2

!----------------------------------------------------------------------------
!                                                                norm2
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Euclidean norm of one degree of freedom of a physical variable
!
! Returns the Euclidean norm of the values that belong to one degree of
! freedom. The degree of freedom is the local number `idof` inside the
! physical variable `ivar`.
!
! The norm is the square root of the sum of squares of those values.
!
! Returns:
!   ans : REAL(DFP) - the norm
!
! Examples
!
! - [test 1](|base|RealVector/examples/Norm2_test_1.F90)
!   with `FMT_DOF` storage
! - [test 2](|base|RealVector/examples/Norm2_test_2.F90)
!   with `FMT_NODES` storage
!
! See also: [[obj_norm2_2]], [[obj_norm2_3]], [[obj_norm2_5]]

INTERFACE Norm2
  MODULE PURE FUNCTION obj_norm2_1(obj, dof, ivar, idof) &
    RESULT(ans)
    CLASS(RealVector_), INTENT(IN) :: obj
    !! the vector
    TYPE(DOF_), INTENT(IN) :: dof
    !! degree of freedom object that describes the layout of `obj`
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: idof
    !! local degree of freedom inside `ivar`
    REAL(DFP) :: ans
    !! Euclidean norm
  END FUNCTION obj_norm2_1
END INTERFACE Norm2

!----------------------------------------------------------------------------
!                                                                norm2
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Euclidean norm of several degrees of freedom of a variable
!
! Returns the Euclidean norm of the values that belong to the local
! degrees of freedom `idof` of the physical variable `ivar`.
!
! One norm covers all selected degrees of freedom. If `idof` is empty,
! the result is 0.
!
! Returns:
!   ans : REAL(DFP) - the norm
!
! Examples
!
! - [test 1](|base|RealVector/examples/Norm2_test_1.F90)
!   with `FMT_DOF` storage
! - [test 2](|base|RealVector/examples/Norm2_test_2.F90)
!   with `FMT_NODES` storage
!
! See also: [[obj_norm2_1]], [[obj_norm2_4]], [[obj_norm2_6]]

INTERFACE Norm2
  MODULE PURE FUNCTION obj_norm2_2(obj, dof, ivar, idof) &
    RESULT(ans)
    CLASS(RealVector_), INTENT(IN) :: obj
    !! the vector
    TYPE(DOF_), INTENT(IN) :: dof
    !! degree of freedom object that describes the layout of `obj`
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: idof(:)
    !! local degrees of freedom inside `ivar`
    REAL(DFP) :: ans
    !! Euclidean norm
  END FUNCTION obj_norm2_2
END INTERFACE Norm2

!----------------------------------------------------------------------------
!                                                                norm2
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Euclidean norm of one global degree of freedom
!
! Returns the Euclidean norm of the values that belong to the global
! degree of freedom `idof`. The global number counts the degrees of
! freedom of all physical variables.
!
! Returns:
!   ans : REAL(DFP) - the norm
!
! Examples
!
! - [test 1](|base|RealVector/examples/Norm2_test_1.F90)
!   with `FMT_DOF` storage
! - [test 2](|base|RealVector/examples/Norm2_test_2.F90)
!   with `FMT_NODES` storage
!
! See also: [[obj_norm2_1]], [[obj_norm2_4]]

INTERFACE Norm2
  MODULE PURE FUNCTION obj_norm2_3(obj, dof, idof) RESULT(ans)
    CLASS(RealVector_), INTENT(IN) :: obj
    !! the vector
    TYPE(DOF_), INTENT(IN) :: dof
    !! degree of freedom object that describes the layout of `obj`
    INTEGER(I4B), INTENT(IN) :: idof
    !! global degree of freedom
    REAL(DFP) :: ans
    !! Euclidean norm
  END FUNCTION obj_norm2_3
END INTERFACE Norm2

!----------------------------------------------------------------------------
!                                                                norm2
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Euclidean norm of several global degrees of freedom
!
! Returns the Euclidean norm of the values that belong to the global
! degrees of freedom `idof`. The global number counts the degrees of
! freedom of all physical variables.
!
! One norm covers all selected degrees of freedom. If `idof` is empty,
! the result is 0.
!
! Returns:
!   ans : REAL(DFP) - the norm
!
! Examples
!
! - [test 1](|base|RealVector/examples/Norm2_test_1.F90)
!   with `FMT_DOF` storage
! - [test 2](|base|RealVector/examples/Norm2_test_2.F90)
!   with `FMT_NODES` storage
!
! See also: [[obj_norm2_2]], [[obj_norm2_3]]

INTERFACE Norm2
  MODULE PURE FUNCTION obj_norm2_4(obj, dof, idof) RESULT(ans)
    CLASS(RealVector_), INTENT(IN) :: obj
    !! the vector
    TYPE(DOF_), INTENT(IN) :: dof
    !! degree of freedom object that describes the layout of `obj`
    INTEGER(I4B), INTENT(IN) :: idof(:)
    !! global degrees of freedom
    REAL(DFP) :: ans
    !! Euclidean norm
  END FUNCTION obj_norm2_4
END INTERFACE Norm2

!----------------------------------------------------------------------------
!                                                                norm2
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Euclidean norm of one space and time component of a variable
!
! Returns the Euclidean norm of the values of the physical variable
! `ivar` for the space component `spaceCompo` and the time component
! `timeCompo`.
!
! Returns:
!   ans : REAL(DFP) - the norm
!
! Examples
!
! - [test 1](|base|RealVector/examples/Norm2_test_1.F90)
!   with `FMT_DOF` storage
! - [test 2](|base|RealVector/examples/Norm2_test_2.F90)
!   with `FMT_NODES` storage
!
! See also: [[obj_norm2_6]], [[obj_norm2_7]]

INTERFACE Norm2
  MODULE PURE FUNCTION obj_norm2_5(obj, dof, ivar, &
                                   spaceCompo, timeCompo) RESULT(ans)
    CLASS(RealVector_), INTENT(IN) :: obj
    !! the vector
    TYPE(DOF_), INTENT(IN) :: dof
    !! degree of freedom object that describes the layout of `obj`
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spaceCompo
    !! space component of the physical variable
    INTEGER(I4B), INTENT(IN) :: timeCompo
    !! time component of the physical variable
    REAL(DFP) :: ans
    !! Euclidean norm
  END FUNCTION obj_norm2_5
END INTERFACE Norm2

!----------------------------------------------------------------------------
!                                                                norm2
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Euclidean norm of one space component and several time components
!
! Returns the Euclidean norm of the values of the physical variable
! `ivar` for the space component `spaceCompo` and all time components
! in `timeCompo`.
!
! One norm covers all selected components. If `timeCompo` is empty,
! the result is 0.
!
! Returns:
!   ans : REAL(DFP) - the norm
!
! Examples
!
! - [test 1](|base|RealVector/examples/Norm2_test_1.F90)
!   with `FMT_DOF` storage
! - [test 2](|base|RealVector/examples/Norm2_test_2.F90)
!   with `FMT_NODES` storage
!
! See also: [[obj_norm2_5]], [[obj_norm2_7]]

INTERFACE Norm2
  MODULE PURE FUNCTION obj_norm2_6(obj, dof, ivar, &
                                   spaceCompo, timeCompo) RESULT(ans)
    CLASS(RealVector_), INTENT(IN) :: obj
    !! the vector
    TYPE(DOF_), INTENT(IN) :: dof
    !! degree of freedom object that describes the layout of `obj`
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spaceCompo
    !! space component of the physical variable
    INTEGER(I4B), INTENT(IN) :: timeCompo(:)
    !! time components of the physical variable
    REAL(DFP) :: ans
    !! Euclidean norm
  END FUNCTION obj_norm2_6
END INTERFACE Norm2

!----------------------------------------------------------------------------
!                                                                norm2
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Euclidean norm of several space components and one time component
!
! Returns the Euclidean norm of the values of the physical variable
! `ivar` for all space components in `spaceCompo` and the time
! component `timeCompo`.
!
! One norm covers all selected components. If `spaceCompo` is empty,
! the result is 0.
!
! Returns:
!   ans : REAL(DFP) - the norm
!
! Examples
!
! - [test 1](|base|RealVector/examples/Norm2_test_1.F90)
!   with `FMT_DOF` storage
! - [test 2](|base|RealVector/examples/Norm2_test_2.F90)
!   with `FMT_NODES` storage
!
! See also: [[obj_norm2_5]], [[obj_norm2_6]]

INTERFACE Norm2
  MODULE PURE FUNCTION obj_norm2_7(obj, dof, ivar, &
                                   spaceCompo, timeCompo) RESULT(ans)
    CLASS(RealVector_), INTENT(IN) :: obj
    !! the vector
    TYPE(DOF_), INTENT(IN) :: dof
    !! degree of freedom object that describes the layout of `obj`
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spaceCompo(:)
    !! space components of the physical variable
    INTEGER(I4B), INTENT(IN) :: timeCompo
    !! time component of the physical variable
    REAL(DFP) :: ans
    !! Euclidean norm
  END FUNCTION obj_norm2_7
END INTERFACE Norm2

END MODULE RealVector_Norm2Methods
