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
! along with this program.  If not, see <https://www.gnu.org/licenses/>

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-17
! summary: Algebraic operators for [[Rank2Tensor_]]
!
! `*` and `/` between two tensors are element-wise. `MATMUL` is the
! single contraction.

SUBMODULE(Rank2Tensor_Method) OperatorMethods
IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                                          +
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add1
ans%T = obj1%T + obj2%T
ans%isSym = obj1%isSym .AND. obj2%isSym
END PROCEDURE obj_Add1

!----------------------------------------------------------------------------
!                                                                          +
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add2
ans%T = obj1%T + obj2
ans%isSym = obj1%isSym
END PROCEDURE obj_Add2

!----------------------------------------------------------------------------
!                                                                          +
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add3
ans%T = obj1 + obj2%T
ans%isSym = obj2%isSym
END PROCEDURE obj_Add3

!----------------------------------------------------------------------------
!                                                                          -
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Minus1
ans%T = obj1%T - obj2%T
ans%isSym = obj1%isSym .AND. obj2%isSym
END PROCEDURE obj_Minus1

!----------------------------------------------------------------------------
!                                                                          -
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Minus2
ans%T = obj1%T - obj2
ans%isSym = obj1%isSym
END PROCEDURE obj_Minus2

!----------------------------------------------------------------------------
!                                                                          -
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Minus3
ans%T = obj1 - obj2%T
ans%isSym = obj2%isSym
END PROCEDURE obj_Minus3

!----------------------------------------------------------------------------
!                                                                          *
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Times1
ans%T = obj1%T * obj2%T
ans%isSym = obj1%isSym .AND. obj2%isSym
END PROCEDURE obj_Times1

!----------------------------------------------------------------------------
!                                                                          *
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Times2
ans%T = obj1%T * obj2
ans%isSym = obj1%isSym
END PROCEDURE obj_Times2

!----------------------------------------------------------------------------
!                                                                          *
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Times3
ans%T = obj1 * obj2%T
ans%isSym = obj2%isSym
END PROCEDURE obj_Times3

!----------------------------------------------------------------------------
!                                                                          /
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Div1
ans%T = obj1%T / obj2%T
ans%isSym = obj1%isSym .AND. obj2%isSym
END PROCEDURE obj_Div1

!----------------------------------------------------------------------------
!                                                                          /
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Div2
ans%T = obj1%T / obj2
ans%isSym = obj1%isSym
END PROCEDURE obj_Div2

!----------------------------------------------------------------------------
!                                                                          /
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Div3
ans%T = obj1 / obj2%T
ans%isSym = obj2%isSym
END PROCEDURE obj_Div3

!----------------------------------------------------------------------------
!                                                                     MATMUL
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_MATMUL1
ans%T = MATMUL(obj1%T, obj2%T)
ans%isSym = .FALSE.
END PROCEDURE obj_MATMUL1

!----------------------------------------------------------------------------
!                                                                     MATMUL
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_MATMUL2
ans = MATMUL(obj1%T, obj2)
END PROCEDURE obj_MATMUL2

!----------------------------------------------------------------------------
!                                                                     MATMUL
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_MATMUL3
ans = MATMUL(obj1, obj2%T)
END PROCEDURE obj_MATMUL3

END SUBMODULE OperatorMethods
