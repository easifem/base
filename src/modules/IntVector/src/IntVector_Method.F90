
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
! date: 2021-02-24
! summary: All methods of the [[IntVector_]] data type
!
! This module gathers the methods of [[IntVector_]]. `USE` it to get
! all of them at once. It holds no code of its own. Each module below
! declares the interfaces of one group of methods.
!
! - [[IntVector_ConstructorMethod]]: allocate, initiate, copy, size and
!   capacity
! - [[IntVector_AppendMethod]]: `Append` and `H_CONCAT`
! - [[IntVector_EnquireMethod]]: `IsAllocated`, `IsInitiated`,
!   `IsPresent` and `.IN.`
! - [[IntVector_GetMethod]]: `Get`, `Get_` and `GetIndex`
! - [[IntVector_SetMethod]]: `Set`, `SetTotalDimension` and
!   `RemoveDuplicates`
! - [[IntVector_IOMethod]]: `Display`
!
! Each name is imported with `USE ..., ONLY` and made `PUBLIC` here.
! When one of these modules gets a new public name, add it here too.

MODULE IntVector_Method
USE IntVector_AppendMethod, ONLY: Append
USE IntVector_AppendMethod, ONLY: H_CONCAT
USE IntVector_ConstructorMethod, ONLY: Shape
USE IntVector_ConstructorMethod, ONLY: SIZE
USE IntVector_ConstructorMethod, ONLY: Capacity
USE IntVector_ConstructorMethod, ONLY: GetTotalDimension
USE IntVector_ConstructorMethod, ONLY: ALLOCATE
USE IntVector_ConstructorMethod, ONLY: DEALLOCATE
USE IntVector_ConstructorMethod, ONLY: Reallocate
USE IntVector_ConstructorMethod, ONLY: Initiate
USE IntVector_ConstructorMethod, ONLY: ASSIGNMENT(=)
USE IntVector_ConstructorMethod, ONLY: IntVector
USE IntVector_ConstructorMethod, ONLY: IntVector_Pointer
USE IntVector_ConstructorMethod, ONLY: Convert
USE IntVector_ConstructorMethod, ONLY: Copy
USE IntVector_ConstructorMethod, ONLY: Copy_
USE IntVector_EnquireMethod, ONLY: OPERATOR(.IN.)
USE IntVector_EnquireMethod, ONLY: IsPresent
USE IntVector_EnquireMethod, ONLY: IsAllocated
USE IntVector_EnquireMethod, ONLY: IsInitiated
USE IntVector_GetMethod, ONLY: Get
USE IntVector_GetMethod, ONLY: Get_
USE IntVector_GetMethod, ONLY: GetIndex
USE IntVector_IOMethod, ONLY: Display
USE IntVector_SetMethod, ONLY: SetTotalDimension
USE IntVector_SetMethod, ONLY: Set
USE IntVector_SetMethod, ONLY: RemoveDuplicates
IMPLICIT NONE
PRIVATE

PUBLIC :: Append
PUBLIC :: H_CONCAT
PUBLIC :: Shape
PUBLIC :: SIZE
PUBLIC :: Capacity
PUBLIC :: GetTotalDimension
PUBLIC :: ALLOCATE
PUBLIC :: DEALLOCATE
PUBLIC :: Reallocate
PUBLIC :: Initiate
PUBLIC :: ASSIGNMENT(=)
PUBLIC :: IntVector
PUBLIC :: IntVector_Pointer
PUBLIC :: Convert
PUBLIC :: Copy
PUBLIC :: Copy_
PUBLIC :: OPERATOR(.IN.)
PUBLIC :: IsPresent
PUBLIC :: IsAllocated
PUBLIC :: IsInitiated
PUBLIC :: Get
PUBLIC :: Get_
PUBLIC :: GetIndex
PUBLIC :: Display
PUBLIC :: SetTotalDimension
PUBLIC :: Set
PUBLIC :: RemoveDuplicates

END MODULE IntVector_Method
