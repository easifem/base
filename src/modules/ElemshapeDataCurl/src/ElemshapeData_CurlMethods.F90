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
! date: 2026-12-23
! summary: Curl with respect to the physical coordinates
!
! Compute the curl of a vector `FEVariable_` at the quadrature points
! from its nodal values and `dNdXt` (or `dNTdXt` for space-time).
! In 3D the curl is a vector. In 2D it is a scalar, the component of the
! curl normal to the plane.
! Fill `dNdXt` (and `dNTdXt`) first, for example with [[Set]].

MODULE ElemshapeData_CurlMethods
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: STElemShapeData_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE
PRIVATE

PUBLIC :: Curl
PUBLIC :: GetCurl

!----------------------------------------------------------------------------
!                                                            GetCurl@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Curl of a vector FEVariable
!
! Returns the curl of `val` as a quadrature, space `FEVariable_`.
! - If `nsd` is 3, the result is a vector with shape `[3, nips]`.
! - If `nsd` is 2, the result is a scalar with shape `[nips]`. It is the
!   third component of the curl.
!
! The routine uses the spatial gradient of `val`, see
! [[obj_GetSpatialGradient14]]. The curl is zero when that gradient is
! zero, for example for a constant `val` or on a facet.
!
! @note
! `val` must hold nodal values. A quadrature variable is not supported.
! `val` must be a vector with `nsd` components, and `nsd` must be 2 or 3.
! In a Debug build, any other input stops the program.
! A Release build does not check the first condition. When the second
! one is false, it leaves `ans` unchanged.
! @endnote
!
! Formula:
!   $$ curl(v)_1 = \frac{\partial v_3}{\partial x_2} -
!   \frac{\partial v_2}{\partial x_3}, \quad
!   curl(v)_2 = \frac{\partial v_1}{\partial x_3} -
!   \frac{\partial v_3}{\partial x_1}, \quad
!   curl(v)_3 = \frac{\partial v_2}{\partial x_1} -
!   \frac{\partial v_1}{\partial x_2} $$
!
! Examples
!
! - [test 1](|base|ElemshapeDataCurl/examples/Curl_test_1.F90) in 2D
! - [test 2](|base|ElemshapeDataCurl/examples/Curl_test_2.F90) in 3D
!
! See also: [[obj_Curl1]], [[obj_GetCurl2]]

INTERFACE GetCurl
  MODULE PURE SUBROUTINE obj_GetCurl1(obj, ans, val)
    CLASS(ElemshapeData_), INTENT(IN) :: obj
    !! element shape data, nsd is 2 or 3
    TYPE(FEVariable_), INTENT(INOUT) :: ans
    !! curl, quadrature space variable
    TYPE(FEVariable_), INTENT(IN) :: val
    !! vector nodal FEVariable with nsd components
  END SUBROUTINE obj_GetCurl1
END INTERFACE GetCurl

!----------------------------------------------------------------------------
!                                                            GetCurl@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Curl of a vector FEVariable at all time points
!
! Returns the curl of `val` at all time points.
! Here `obj(ipt)` is the shape data at time quadrature point `ipt`.
! The result is a quadrature, space-time `FEVariable_`.
! In the shapes below, `nips` is the largest number of quadrature
! points in `obj`.
!
! - If `nsd` is 3, the result is a vector with shape `[3, nips, nipt]`.
! - If `nsd` is 2, the result is a scalar with shape `[nips, nipt]`.
!
! If `obj(ipt)` has fewer quadrature points than `nips`, the entries
! for the missing points of time point `ipt` are zero.
! `obj` must have at least one entry.
! The formula is given in [[obj_GetCurl1]].
!
! @note
! `val` must hold nodal values. A quadrature variable is not supported.
! `val` must be a vector with `nsd` components, and `nsd` must be 2 or 3.
! In a Debug build, any other input stops the program.
! A Release build does not check the first condition. When the second
! one is false, it leaves `ans` unchanged.
! @endnote
!
! Examples
!
! - [test 1](|base|ElemshapeDataCurl/examples/Curl_test_1.F90) in 2D,
! space-time blocks
!
! See also: [[obj_Curl2]], [[obj_GetCurl1]]

INTERFACE GetCurl
  MODULE PURE SUBROUTINE obj_GetCurl2(obj, ans, val)
    CLASS(STElemshapeData_), INTENT(IN) :: obj(:)
    !! space-time shape data at each time point, nsd is 2 or 3
    TYPE(FEVariable_), INTENT(INOUT) :: ans
    !! curl, quadrature space-time variable
    TYPE(FEVariable_), INTENT(IN) :: val
    !! vector nodal FEVariable with nsd components
  END SUBROUTINE obj_GetCurl2
END INTERFACE GetCurl

!----------------------------------------------------------------------------
!                                                               Curl@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Function form of the curl of a vector FEVariable
!
! Returns the curl of `val` as a quadrature `FEVariable_`.
! It is a vector in 3D and a scalar in 2D.
! The result is the same as that of [[obj_GetCurl1]].
!
! Examples
!
! - [test 1](|base|ElemshapeDataCurl/examples/Curl_test_1.F90) in 2D
! - [test 2](|base|ElemshapeDataCurl/examples/Curl_test_2.F90) in 3D
!
! See also: [[obj_GetCurl1]]

INTERFACE Curl
  MODULE PURE FUNCTION obj_Curl1(obj, val) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: obj
    !! element shape data, nsd is 2 or 3
    TYPE(FEVariable_), INTENT(IN) :: val
    !! vector nodal FEVariable with nsd components
    TYPE(FEVariable_) :: ans
    !! curl, quadrature space variable
  END FUNCTION obj_Curl1
END INTERFACE Curl

!----------------------------------------------------------------------------
!                                                               Curl@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Function form of the curl at all time points
!
! Returns the curl of `val` at all time points.
! `obj(ipt)` is the shape data at time quadrature point `ipt`.
! The result is the same as that of [[obj_GetCurl2]].
!
! Examples
!
! - [test 1](|base|ElemshapeDataCurl/examples/Curl_test_1.F90) in 2D,
! space-time blocks
!
! See also: [[obj_GetCurl2]]

INTERFACE Curl
  MODULE PURE FUNCTION obj_Curl2(obj, val) RESULT(ans)
    CLASS(STElemshapeData_), INTENT(IN) :: obj(:)
    !! space-time shape data at each time point, nsd is 2 or 3
    TYPE(FEVariable_), INTENT(IN) :: val
    !! vector nodal FEVariable with nsd components
    TYPE(FEVariable_) :: ans
    !! curl, quadrature space-time variable
  END FUNCTION obj_Curl2
END INTERFACE Curl

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE ElemshapeData_CurlMethods
