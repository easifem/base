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

MODULE RealVector_Norm2ErrorMethods
USE BaseType, ONLY: DOF_
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B

IMPLICIT NONE
PRIVATE

PUBLIC :: Norm2Error

!----------------------------------------------------------------------------
!                                                                Norm2Error
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-01-31
! summary: 2-norm of the difference of one degree of freedom in two vectors
!
! Returns the 2-norm of the error between `obj2` and `obj`.
! The sum runs over one degree of freedom of one physical variable.
! `idofobj` is a local number inside the variable `ivarobj`.
!
! Each vector has its own `DOF_` map, variable and degree of freedom.
! Both selections must have the same number of nodes.
! In a debug build the program stops with ERROR STOP when they differ.
!
! Formula:
!
!   $$ ans = \sqrt{\sum_i (obj2_i - obj_i)^2} $$
!
! Examples
!
! - [test 1](|base|RealVector/examples/Norm2Error_test_1.F90)
!
! See also: [[RealVector_Norm2ErrorMethods:obj_norm2error_2]]

INTERFACE Norm2Error
  MODULE PURE FUNCTION obj_norm2error_1(obj, dofobj, ivarobj, &
                       idofobj, obj2, dofobj2, ivarobj2, idofobj2) RESULT(ans)
    CLASS(RealVector_), INTENT(IN) :: obj
    !! the first vector
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: ivarobj
    !! physical variable of `obj`
    INTEGER(I4B), INTENT(IN) :: idofobj
    !! local degree of freedom of `ivarobj` in `obj`
    CLASS(RealVector_), INTENT(IN) :: obj2
    !! the second vector
    TYPE(DOF_), INTENT(IN) :: dofobj2
    !! degree of freedom map of `obj2`
    INTEGER(I4B), INTENT(IN) :: ivarobj2
    !! physical variable of `obj2`
    INTEGER(I4B), INTENT(IN) :: idofobj2
    !! local degree of freedom of `ivarobj2` in `obj2`
    REAL(DFP) :: ans
    !! 2-norm of the error
  END FUNCTION obj_norm2error_1
END INTERFACE Norm2Error

!----------------------------------------------------------------------------
!                                                                Norm2Error
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-01-31
! summary: 2-norm of the difference of several degrees of freedom
!
! Returns the 2-norm of the error between `obj2` and `obj`.
! The sum runs over several degrees of freedom of one variable.
! The degrees of freedom are local numbers inside the variable.
!
! The `k`-th entry of `idofobj` pairs with the `k`-th entry of
! `idofobj2`. Both lists must have the same size.
! Each pair must have the same number of nodes.
! In a debug build the program stops with ERROR STOP when the list
! sizes or the node counts differ.
! The result is one norm over all pairs, not a sum of norms.
!
! Formula:
!
!   $$ ans = \sqrt{\sum_k \sum_i (obj2_{k,i} - obj_{k,i})^2} $$
!
! Examples
!
! - [test 2](|base|RealVector/examples/Norm2Error_test_2.F90)
!
! See also: [[RealVector_Norm2ErrorMethods:obj_norm2error_1]]

INTERFACE Norm2Error
  MODULE PURE FUNCTION obj_norm2error_2(obj, dofobj, ivarobj, &
                       idofobj, obj2, dofobj2, ivarobj2, idofobj2) RESULT(ans)
    CLASS(RealVector_), INTENT(IN) :: obj
    !! the first vector
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: ivarobj
    !! physical variable of `obj`
    INTEGER(I4B), INTENT(IN) :: idofobj(:)
    !! local degrees of freedom of `ivarobj` in `obj`
    CLASS(RealVector_), INTENT(IN) :: obj2
    !! the second vector
    TYPE(DOF_), INTENT(IN) :: dofobj2
    !! degree of freedom map of `obj2`
    INTEGER(I4B), INTENT(IN) :: ivarobj2
    !! physical variable of `obj2`
    INTEGER(I4B), INTENT(IN) :: idofobj2(:)
    !! local degrees of freedom of `ivarobj2` in `obj2`,
    !! `SIZE(idofobj2)` equals `SIZE(idofobj)`
    REAL(DFP) :: ans
    !! 2-norm of the error
  END FUNCTION obj_norm2error_2
END INTERFACE Norm2Error

!----------------------------------------------------------------------------
!                                                                Norm2Error
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-01-31
! summary: 2-norm of the difference of one degree of freedom, global number
!
! Returns the 2-norm of the error between `obj2` and `obj`.
! The sum runs over one degree of freedom of the whole vector.
! `idofobj` is the global number of the degree of freedom.
!
! Both selections must have the same number of nodes.
! In a debug build the program stops with ERROR STOP when they differ.
!
! Formula:
!
!   $$ ans = \sqrt{\sum_i (obj2_i - obj_i)^2} $$
!
! Examples
!
! - [test 3](|base|RealVector/examples/Norm2Error_test_3.F90)
!
! See also: [[RealVector_Norm2ErrorMethods:obj_norm2error_1]]

INTERFACE Norm2Error
  MODULE PURE FUNCTION obj_norm2error_3(obj, dofobj, idofobj, obj2, &
                                        dofobj2, idofobj2) RESULT(ans)
    CLASS(RealVector_), INTENT(IN) :: obj
    !! the first vector
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: idofobj
    !! global degree of freedom number in `obj`
    CLASS(RealVector_), INTENT(IN) :: obj2
    !! the second vector
    TYPE(DOF_), INTENT(IN) :: dofobj2
    !! degree of freedom map of `obj2`
    INTEGER(I4B), INTENT(IN) :: idofobj2
    !! global degree of freedom number in `obj2`
    REAL(DFP) :: ans
    !! 2-norm of the error
  END FUNCTION obj_norm2error_3
END INTERFACE Norm2Error

!----------------------------------------------------------------------------
!                                                                Norm2Error
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-01-31
! summary: 2-norm of the difference of several degrees of freedom, global
!
! Returns the 2-norm of the error between `obj2` and `obj`.
! The sum runs over several degrees of freedom of the vector.
! `idofobj` holds the global numbers of the degrees of freedom.
!
! The `k`-th entry of `idofobj` pairs with the `k`-th entry of
! `idofobj2`. Both lists must have the same size.
! Each pair must have the same number of nodes.
! In a debug build the program stops with ERROR STOP when the list
! sizes or the node counts differ.
! The result is one norm over all pairs, not a sum of norms.
!
! Formula:
!
!   $$ ans = \sqrt{\sum_k \sum_i (obj2_{k,i} - obj_{k,i})^2} $$
!
! Examples
!
! - [test 4](|base|RealVector/examples/Norm2Error_test_4.F90)
!
! See also: [[RealVector_Norm2ErrorMethods:obj_norm2error_3]]

INTERFACE Norm2Error
  MODULE PURE FUNCTION obj_norm2error_4(obj, dofobj, idofobj, obj2, &
                                        dofobj2, idofobj2) RESULT(ans)
    CLASS(RealVector_), INTENT(IN) :: obj
    !! the first vector
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: idofobj(:)
    !! global degree of freedom numbers in `obj`
    CLASS(RealVector_), INTENT(IN) :: obj2
    !! the second vector
    TYPE(DOF_), INTENT(IN) :: dofobj2
    !! degree of freedom map of `obj2`
    INTEGER(I4B), INTENT(IN) :: idofobj2(:)
    !! global degree of freedom numbers in `obj2`,
    !! `SIZE(idofobj2)` equals `SIZE(idofobj)`
    REAL(DFP) :: ans
    !! 2-norm of the error
  END FUNCTION obj_norm2error_4
END INTERFACE Norm2Error

!----------------------------------------------------------------------------
!                                                                Norm2Error
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-01-31
! summary: 2-norm of the difference of one space-time component
!
! Returns the 2-norm of the error between `obj2` and `obj`.
! The sum runs over one space component and one time component
! of one physical variable.
!
! Each vector has its own `DOF_` map, variable and components.
! Both selections must have the same number of nodes.
! In a debug build the program stops with ERROR STOP when they differ.
!
! Formula:
!
!   $$ ans = \sqrt{\sum_i (obj2_i - obj_i)^2} $$
!
! Examples
!
! - [test 5](|base|RealVector/examples/Norm2Error_test_5.F90)
!
! See also: [[RealVector_Norm2ErrorMethods:obj_norm2error_6]],
! [[RealVector_Norm2ErrorMethods:obj_norm2error_7]]

INTERFACE Norm2Error
  MODULE PURE FUNCTION obj_norm2error_5(obj, dofobj, ivarobj, &
                       spaceCompoObj, timeCompoObj, obj2, dofobj2, ivarobj2, &
                                    spaceCompoobj2, timeCompoobj2) RESULT(ans)
    CLASS(RealVector_), INTENT(IN) :: obj
    !! the first vector
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: ivarobj
    !! physical variable of `obj`
    INTEGER(I4B), INTENT(IN) :: spaceCompoObj
    !! space component of `ivarobj` in `obj`
    INTEGER(I4B), INTENT(IN) :: timeCompoObj
    !! time component of `ivarobj` in `obj`
    CLASS(RealVector_), INTENT(IN) :: obj2
    !! the second vector
    TYPE(DOF_), INTENT(IN) :: dofobj2
    !! degree of freedom map of `obj2`
    INTEGER(I4B), INTENT(IN) :: ivarobj2
    !! physical variable of `obj2`
    INTEGER(I4B), INTENT(IN) :: spaceCompoobj2
    !! space component of `ivarobj2` in `obj2`
    INTEGER(I4B), INTENT(IN) :: timeCompoobj2
    !! time component of `ivarobj2` in `obj2`
    REAL(DFP) :: ans
    !! 2-norm of the error
  END FUNCTION obj_norm2error_5
END INTERFACE Norm2Error

!----------------------------------------------------------------------------
!                                                                Norm2Error
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-01-31
! summary: 2-norm of the difference over several time components
!
! Returns the 2-norm of the error between `obj2` and `obj`.
! The sum runs over one space component and several time
! components of one physical variable.
!
! The `k`-th entry of `timeCompoObj` pairs with the `k`-th entry of
! `timeCompoobj2`. Both lists must have the same size.
! Each pair must have the same number of nodes.
! In a debug build the program stops with ERROR STOP when the list
! sizes or the node counts differ.
! The result is one norm over all pairs, not a sum of norms.
!
! Formula:
!
!   $$ ans = \sqrt{\sum_k \sum_i (obj2_{k,i} - obj_{k,i})^2} $$
!
! Examples
!
! - [test 6](|base|RealVector/examples/Norm2Error_test_6.F90)
!
! See also: [[RealVector_Norm2ErrorMethods:obj_norm2error_5]]

INTERFACE Norm2Error
  MODULE PURE FUNCTION obj_norm2error_6(obj, dofobj, ivarobj, &
                       spaceCompoObj, timeCompoObj, obj2, dofobj2, ivarobj2, &
                                    spaceCompoobj2, timeCompoobj2) RESULT(ans)
    CLASS(RealVector_), INTENT(IN) :: obj
    !! the first vector
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: ivarobj
    !! physical variable of `obj`
    INTEGER(I4B), INTENT(IN) :: spaceCompoObj
    !! space component of `ivarobj` in `obj`
    INTEGER(I4B), INTENT(IN) :: timeCompoObj(:)
    !! time components of `ivarobj` in `obj`
    CLASS(RealVector_), INTENT(IN) :: obj2
    !! the second vector
    TYPE(DOF_), INTENT(IN) :: dofobj2
    !! degree of freedom map of `obj2`
    INTEGER(I4B), INTENT(IN) :: ivarobj2
    !! physical variable of `obj2`
    INTEGER(I4B), INTENT(IN) :: spaceCompoobj2
    !! space component of `ivarobj2` in `obj2`
    INTEGER(I4B), INTENT(IN) :: timeCompoobj2(:)
    !! time components of `ivarobj2` in `obj2`,
    !! `SIZE(timeCompoobj2)` equals `SIZE(timeCompoObj)`
    REAL(DFP) :: ans
    !! 2-norm of the error
  END FUNCTION obj_norm2error_6
END INTERFACE Norm2Error

!----------------------------------------------------------------------------
!                                                                Norm2Error
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-01-31
! summary: 2-norm of the difference over several space components
!
! Returns the 2-norm of the error between `obj2` and `obj`.
! The sum runs over several space components and one time
! component of one physical variable.
!
! The `k`-th entry of `spaceCompoObj` pairs with the `k`-th entry of
! `spaceCompoobj2`. Both lists must have the same size.
! Each pair must have the same number of nodes.
! In a debug build the program stops with ERROR STOP when the list
! sizes or the node counts differ.
! The result is one norm over all pairs, not a sum of norms.
!
! Formula:
!
!   $$ ans = \sqrt{\sum_k \sum_i (obj2_{k,i} - obj_{k,i})^2} $$
!
! Examples
!
! - [test 7](|base|RealVector/examples/Norm2Error_test_7.F90)
!
! See also: [[RealVector_Norm2ErrorMethods:obj_norm2error_5]]

INTERFACE Norm2Error
  MODULE PURE FUNCTION obj_norm2error_7(obj, dofobj, ivarobj, &
                       spaceCompoObj, timeCompoObj, obj2, dofobj2, ivarobj2, &
                                    spaceCompoobj2, timeCompoobj2) RESULT(ans)
    CLASS(RealVector_), INTENT(IN) :: obj
    !! the first vector
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: ivarobj
    !! physical variable of `obj`
    INTEGER(I4B), INTENT(IN) :: spaceCompoObj(:)
    !! space components of `ivarobj` in `obj`
    INTEGER(I4B), INTENT(IN) :: timeCompoObj
    !! time component of `ivarobj` in `obj`
    CLASS(RealVector_), INTENT(IN) :: obj2
    !! the second vector
    TYPE(DOF_), INTENT(IN) :: dofobj2
    !! degree of freedom map of `obj2`
    INTEGER(I4B), INTENT(IN) :: ivarobj2
    !! physical variable of `obj2`
    INTEGER(I4B), INTENT(IN) :: spaceCompoobj2(:)
    !! space components of `ivarobj2` in `obj2`,
    !! `SIZE(spaceCompoobj2)` equals `SIZE(spaceCompoObj)`
    INTEGER(I4B), INTENT(IN) :: timeCompoobj2
    !! time component of `ivarobj2` in `obj2`
    REAL(DFP) :: ans
    !! 2-norm of the error
  END FUNCTION obj_norm2error_7
END INTERFACE Norm2Error

END MODULE RealVector_Norm2ErrorMethods
