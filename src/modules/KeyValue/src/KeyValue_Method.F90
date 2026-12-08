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
! date: 4 March 2021
! summary: This module contains interfaces of methods related to [[keyvalue_]]
!
!### Usage
!
! ```fortran
! program main
! use easifem
! implicit none
! type( keyvalue_ ) :: obj
! real( dfp ) :: vec( 3 ), mat( 3, 3 )
! call random_number( vec )
! call random_number( mat )
! obj = keyvalue( 'real-rank-0', 1.0_dfp )
! obj = 1.0_dfp
! call display( obj, 'obj' )
! obj = keyvalue( 'real-rank-1', vec )
! obj = [1.0_dfp, 1.0_dfp, 1.0_dfp]
! call display( obj, 'obj' )
! obj = keyvalue( 'real-rank-2', mat )
! call display( obj, 'obj' )
! end program main
! ```

MODULE KeyValue_Method
USE BaseType
USE GlobalData
USE String_Class, ONLY:String
IMPLICIT NONE
PRIVATE
INTEGER, PARAMETER :: REAL_RANK_0 = 0
INTEGER, PARAMETER :: REAL_RANK_1 = 1
INTEGER, PARAMETER :: REAL_RANK_2 = 2
INTEGER, PARAMETER :: INT_RANK_0 = 3
INTEGER, PARAMETER :: INT_RANK_1 = 4
INTEGER, PARAMETER :: INT_RANK_2 = 5

!----------------------------------------------------------------------------
!                                                                  Initiate
!----------------------------------------------------------------------------

!> author: Dr. Vikas Sharma
! date: 2026-11-26
! summary: Initiates a [[KeyValue_]] from a character key and a real scalar
!
! Sets the key of `obj` to `Key`.
! Stores `Value` in `obj%Value(1,1)`, which has shape `[1,1]`.
! Sets `obj%DataType` to `Real_Rank_0`.
!
! Examples
!
! - [test 1](|base|KeyValue/examples/Initiate_test_1.F90)
!
! See also: [[Initiate2]], [[Initiate3]], [[Initiate5]]

INTERFACE
MODULE PURE SUBROUTINE Initiate1( obj, Key, Value )
  CLASS( keyValue_ ), INTENT( INOUT ) :: obj
  !! the object to initiate
  CHARACTER( LEN = * ), INTENT( IN ) :: Key
  !! the key
  REAL( DFP ), INTENT( IN ) :: Value
  !! the real scalar to store
END SUBROUTINE Initiate1
END INTERFACE

!----------------------------------------------------------------------------
!                                                                  Initiate
!----------------------------------------------------------------------------

!> author: Dr. Vikas Sharma
! date: 2026-11-26
! summary: Initiates a [[KeyValue_]] from a `String` key and a real scalar
!
! Sets the key of `obj` to `Key`.
! Stores `Value` in `obj%Value(1,1)`, which has shape `[1,1]`.
! Sets `obj%DataType` to `Real_Rank_0`.
!
! See also: [[Initiate1]]

INTERFACE
MODULE PURE SUBROUTINE Initiate2( obj, Key, Value )
  CLASS( keyValue_ ), INTENT( INOUT ) :: obj
  !! the object to initiate
  TYPE( String ), INTENT( IN ) :: Key
  !! the key
  REAL( DFP ), INTENT( IN ) :: Value
  !! the real scalar to store
END SUBROUTINE Initiate2
END INTERFACE

!----------------------------------------------------------------------------
!                                                                  Initiate
!----------------------------------------------------------------------------

!> author: Dr. Vikas Sharma
! date: 2026-11-26
! summary: Initiates a [[KeyValue_]] from a character key and a real vector
!
! Sets the key of `obj` to `Key`.
! Stores `Value` as one column in `obj%Value`, which has shape
! `[SIZE(Value), 1]`.
! Sets `obj%DataType` to `Real_Rank_1`.
!
! See also: [[Initiate1]]

INTERFACE
MODULE PURE SUBROUTINE Initiate3( obj, Key, Value )
  CLASS( keyValue_ ), INTENT( INOUT ) :: obj
  !! the object to initiate
  CHARACTER( LEN = * ), INTENT( IN ) :: Key
  !! the key
  REAL( DFP ), INTENT( IN ) :: Value( : )
  !! the real vector to store
END SUBROUTINE Initiate3
END INTERFACE

!----------------------------------------------------------------------------
!                                                                  Initiate
!----------------------------------------------------------------------------

!> author: Dr. Vikas Sharma
! date: 2026-11-26
! summary: Initiates a [[KeyValue_]] from a `String` key and a real vector
!
! Sets the key of `obj` to `Key`.
! Stores `Value` as one column in `obj%Value`, which has shape
! `[SIZE(Value), 1]`.
! Sets `obj%DataType` to `Real_Rank_1`.
!
! See also: [[Initiate1]]

INTERFACE
MODULE PURE SUBROUTINE Initiate4( obj, Key, Value )
  CLASS( keyValue_ ), INTENT( INOUT ) :: obj
  !! the object to initiate
  TYPE( String ), INTENT( IN ) :: Key
  !! the key
  REAL( DFP ), INTENT( IN ) :: Value( : )
  !! the real vector to store
END SUBROUTINE Initiate4
END INTERFACE

!----------------------------------------------------------------------------
!                                                                  Initiate
!----------------------------------------------------------------------------

!> author: Dr. Vikas Sharma
! date: 2026-11-26
! summary: Initiates a [[KeyValue_]] from a character key and a real matrix
!
! Sets the key of `obj` to `Key`.
! Copies `Value` to `obj%Value`, which has the shape of `Value`.
! Sets `obj%DataType` to `Real_Rank_2`.
!
! See also: [[Initiate1]]

INTERFACE
MODULE PURE SUBROUTINE Initiate5( obj, Key, Value )
  CLASS( keyValue_ ), INTENT( INOUT ) :: obj
  !! the object to initiate
  CHARACTER( LEN = * ), INTENT( IN ) :: Key
  !! the key
  REAL( DFP ), INTENT( IN ) :: Value( :, : )
  !! the real matrix to store
END SUBROUTINE Initiate5
END INTERFACE

!----------------------------------------------------------------------------
!                                                                  Initiate
!----------------------------------------------------------------------------

!> author: Dr. Vikas Sharma
! date: 2026-11-26
! summary: Initiates a [[KeyValue_]] from a `String` key and a real matrix
!
! Sets the key of `obj` to `Key`.
! Copies `Value` to `obj%Value`, which has the shape of `Value`.
! Sets `obj%DataType` to `Real_Rank_2`.
!
! See also: [[Initiate1]]

INTERFACE
MODULE PURE SUBROUTINE Initiate6( obj, Key, Value )
  CLASS( keyValue_ ), INTENT( INOUT ) :: obj
  !! the object to initiate
  TYPE( String ), INTENT( IN ) :: Key
  !! the key
  REAL( DFP ), INTENT( IN ) :: Value( :, : )
  !! the real matrix to store
END SUBROUTINE Initiate6
END INTERFACE

!----------------------------------------------------------------------------
!                                                                  Initiate
!----------------------------------------------------------------------------

!> author: Dr. Vikas Sharma
! date: 2026-11-26
! summary: Initiates a [[KeyValue_]] from a character key and an integer
!
! Sets the key of `obj` to `Key`.
! Stores `Value` in `obj%Value(1,1)`, which has shape `[1,1]`.
! Sets `obj%DataType` to `Int_Rank_0`.
!
! Examples
!
! - [test 2](|base|KeyValue/examples/Initiate_test_2.F90)
!
! See also: [[Initiate8]], [[Initiate9]], [[Initiate11]]

INTERFACE
MODULE PURE SUBROUTINE Initiate7( obj, Key, Value )
  CLASS( keyValue_ ), INTENT( INOUT ) :: obj
  !! the object to initiate
  CHARACTER( LEN = * ), INTENT( IN ) :: Key
  !! the key
  INTEGER( I4B ), INTENT( IN ) :: Value
  !! the integer to store
END SUBROUTINE Initiate7
END INTERFACE

!----------------------------------------------------------------------------
!                                                                  Initiate
!----------------------------------------------------------------------------

!> author: Dr. Vikas Sharma
! date: 2026-11-26
! summary: Initiates a [[KeyValue_]] from a `String` key and an integer
!
! Sets the key of `obj` to `Key`.
! Stores `Value` in `obj%Value(1,1)`, which has shape `[1,1]`.
! Sets `obj%DataType` to `Int_Rank_0`.
!
! See also: [[Initiate7]]

INTERFACE
MODULE PURE SUBROUTINE Initiate8( obj, Key, Value )
  CLASS( keyValue_ ), INTENT( INOUT ) :: obj
  !! the object to initiate
  TYPE( String ), INTENT( IN ) :: Key
  !! the key
  INTEGER( I4B ), INTENT( IN ) :: Value
  !! the integer to store
END SUBROUTINE Initiate8
END INTERFACE

!----------------------------------------------------------------------------
!                                                                  Initiate
!----------------------------------------------------------------------------

!> author: Dr. Vikas Sharma
! date: 2026-11-26
! summary: Initiates a [[KeyValue_]] from a character key and an integer
!   vector
!
! Sets the key of `obj` to `Key`.
! Stores `Value` as one real column in `obj%Value`, which has shape
! `[SIZE(Value), 1]`.
! Sets `obj%DataType` to `Int_Rank_1`.
!
! See also: [[Initiate7]]

INTERFACE
MODULE PURE SUBROUTINE Initiate9( obj, Key, Value )
  CLASS( keyValue_ ), INTENT( INOUT ) :: obj
  !! the object to initiate
  CHARACTER( LEN = * ), INTENT( IN ) :: Key
  !! the key
  INTEGER( I4B ), INTENT( IN ) :: Value( : )
  !! the integer vector to store
END SUBROUTINE Initiate9
END INTERFACE

!----------------------------------------------------------------------------
!                                                                  Initiate
!----------------------------------------------------------------------------

!> author: Dr. Vikas Sharma
! date: 2026-11-26
! summary: Initiates a [[KeyValue_]] from a `String` key and an integer
!   vector
!
! Sets the key of `obj` to `Key`.
! Stores `Value` as one real column in `obj%Value`, which has shape
! `[SIZE(Value), 1]`.
! Sets `obj%DataType` to `Int_Rank_1`.
!
! See also: [[Initiate7]]

INTERFACE
MODULE PURE SUBROUTINE Initiate10( obj, Key, Value )
  CLASS( keyValue_ ), INTENT( INOUT ) :: obj
  !! the object to initiate
  TYPE( String ), INTENT( IN ) :: Key
  !! the key
  INTEGER( I4B ), INTENT( IN ) :: Value( : )
  !! the integer vector to store
END SUBROUTINE Initiate10
END INTERFACE

!----------------------------------------------------------------------------
!                                                                  Initiate
!----------------------------------------------------------------------------

!> author: Dr. Vikas Sharma
! date: 2026-11-26
! summary: Initiates a [[KeyValue_]] from a character key and an integer
!   matrix
!
! Sets the key of `obj` to `Key`.
! Converts `Value` to real numbers and stores it in `obj%Value`.
! The shape of `obj%Value` is the shape of `Value`.
! Sets `obj%DataType` to `Int_Rank_2`.
!
! Examples
!
! - [test 2](|base|KeyValue/examples/Initiate_test_2.F90)
!
! See also: [[Initiate12]]

INTERFACE
MODULE PURE SUBROUTINE Initiate11( obj, Key, Value )
  CLASS( keyValue_ ), INTENT( INOUT ) :: obj
  !! the object to initiate
  CHARACTER( LEN = * ), INTENT( IN ) :: Key
  !! the key
  INTEGER( I4B ), INTENT( IN ) :: Value( :, : )
  !! the integer matrix to store
END SUBROUTINE Initiate11
END INTERFACE

!----------------------------------------------------------------------------
!                                                                  Initiate
!----------------------------------------------------------------------------

!> author: Dr. Vikas Sharma
! date: 2026-11-26
! summary: Initiates a [[KeyValue_]] from a `String` key and an integer
!   matrix
!
! Sets the key of `obj` to `Key`.
! Converts `Value` to real numbers and stores it in `obj%Value`.
! The shape of `obj%Value` is the shape of `Value`.
! Sets `obj%DataType` to `Int_Rank_2`.
!
! See also: [[Initiate11]]

INTERFACE
MODULE PURE SUBROUTINE Initiate12( obj, Key, Value )
  CLASS( keyValue_ ), INTENT( INOUT ) :: obj
  !! the object to initiate
  TYPE( String ), INTENT( IN ) :: Key
  !! the key
  INTEGER( I4B ), INTENT( IN ) :: Value( :, : )
  !! the integer matrix to store
END SUBROUTINE Initiate12
END INTERFACE

!----------------------------------------------------------------------------
!                                                                  Initiate
!----------------------------------------------------------------------------

!> author: Dr. Vikas Sharma
! date: 2026-11-26
! summary: Initiates a [[KeyValue_]] as a copy of another one
!
! Copies the key and `DataType` of `obj2` into `obj`.
! Copies `obj2%Value` into `obj%Value` if `obj2%Value` is allocated.
!
! @note
! If `obj2%Value` is not allocated, this routine leaves `obj%Value`
! unchanged.
! @endnote
!
! Examples
!
! - [test 2](|base|KeyValue/examples/Initiate_test_2.F90)

INTERFACE
MODULE PURE SUBROUTINE Initiate13( obj, obj2 )
  CLASS( keyValue_ ), INTENT( INOUT ) :: obj
  !! the object to initiate
  CLASS( keyValue_ ), INTENT( IN ) :: obj2
  !! the object to copy from
END SUBROUTINE Initiate13
END INTERFACE

INTERFACE Initiate
  MODULE PROCEDURE Initiate1, Initiate2, Initiate3, Initiate4, &
    & Initiate5, Initiate6, Initiate7, Initiate8, Initiate9, &
    & Initiate10, Initiate11, Initiate12, Initiate13
END INTERFACE Initiate

PUBLIC :: Initiate

!----------------------------------------------------------------------------
!                                                                  KeyValue
!----------------------------------------------------------------------------

!> author: Dr. Vikas Sharma
! date: 2026-11-26
! summary: Returns a [[KeyValue_]] built from a character key and a real
!   scalar
!
! Returns a [[KeyValue_]] with key `Key` and value `Value`.
! The result has `DataType` equal to `Real_Rank_0`.
! The generic name is `KeyValue`.
! The function is elemental, so it also accepts arrays of keys and values.
!
! Examples
!
! - [test 1](|base|KeyValue/examples/KeyValue_test_1.F90)
!
! See also: [[Initiate1]]

INTERFACE
MODULE ELEMENTAL FUNCTION Constructor1( Key, Value ) RESULT( Ans )
  TYPE( keyValue_ ) :: Ans
  !! the new object
  CHARACTER( LEN = * ), INTENT( IN ) :: Key
  !! the key
  REAL( DFP ), INTENT( IN ) :: Value
  !! the real scalar to store
END FUNCTION Constructor1
END INTERFACE

!----------------------------------------------------------------------------
!                                                                  KeyValue
!----------------------------------------------------------------------------

!> author: Dr. Vikas Sharma
! date: 2026-11-26
! summary: Returns a [[KeyValue_]] built from a `String` key and a real
!   scalar
!
! Returns a [[KeyValue_]] with key `Key` and value `Value`.
! The result has `DataType` equal to `Real_Rank_0`.
! The function is elemental, so it also accepts arrays of keys and values.
!
! See also: [[Constructor1]], [[Initiate2]]

INTERFACE
MODULE ELEMENTAL FUNCTION Constructor2( Key, Value ) RESULT( Ans )
  TYPE( keyValue_ ) :: Ans
  !! the new object
  TYPE( String ), INTENT( IN ) :: Key
  !! the key
  REAL( DFP ), INTENT( IN ) :: Value
  !! the real scalar to store
END FUNCTION Constructor2
END INTERFACE

!----------------------------------------------------------------------------
!                                                                  KeyValue
!----------------------------------------------------------------------------

!> author: Dr. Vikas Sharma
! date: 2026-11-26
! summary: Returns a [[KeyValue_]] built from a character key and a real
!   vector
!
! Returns a [[KeyValue_]] with key `Key` and value `Value`.
! The function stores the vector as one column.
! `Ans%Value` has shape `[SIZE(Value), 1]`.
! The result has `DataType` equal to `Real_Rank_1`.
!
! See also: [[Constructor1]], [[Initiate3]]

INTERFACE
MODULE PURE FUNCTION Constructor3( Key, Value ) RESULT( Ans )
  TYPE( keyValue_ ) :: Ans
  !! the new object
  CHARACTER( LEN = * ), INTENT( IN ) :: Key
  !! the key
  REAL( DFP ), INTENT( IN ) :: Value( : )
  !! the real vector to store
END FUNCTION Constructor3
END INTERFACE

!----------------------------------------------------------------------------
!                                                                  KeyValue
!----------------------------------------------------------------------------

!> author: Dr. Vikas Sharma
! date: 2026-11-26
! summary: Returns a [[KeyValue_]] built from a `String` key and a real
!   vector
!
! Returns a [[KeyValue_]] with key `Key` and value `Value`.
! The function stores the vector as one column.
! `Ans%Value` has shape `[SIZE(Value), 1]`.
! The result has `DataType` equal to `Real_Rank_1`.
!
! See also: [[Constructor1]], [[Initiate4]]

INTERFACE
MODULE PURE FUNCTION Constructor4( Key, Value ) RESULT( Ans )
  TYPE( keyValue_ ) :: Ans
  !! the new object
  TYPE( String ), INTENT( IN ) :: Key
  !! the key
  REAL( DFP ), INTENT( IN ) :: Value( : )
  !! the real vector to store
END FUNCTION Constructor4
END INTERFACE

!----------------------------------------------------------------------------
!                                                                  KeyValue
!----------------------------------------------------------------------------

!> author: Dr. Vikas Sharma
! date: 2026-11-26
! summary: Returns a [[KeyValue_]] built from a character key and a real
!   matrix
!
! Returns a [[KeyValue_]] with key `Key` and value `Value`.
! The shape of `Ans%Value` is the shape of `Value`.
! The result has `DataType` equal to `Real_Rank_2`.
!
! See also: [[Constructor1]], [[Initiate5]]

INTERFACE
MODULE PURE FUNCTION Constructor5( Key, Value ) RESULT( Ans )
  TYPE( keyValue_ ) :: Ans
  !! the new object
  CHARACTER( LEN = * ), INTENT( IN ) :: Key
  !! the key
  REAL( DFP ), INTENT( IN ) :: Value( :, : )
  !! the real matrix to store
END FUNCTION Constructor5
end INTERFACE

!----------------------------------------------------------------------------
!                                                                  KeyValue
!----------------------------------------------------------------------------

!> author: Dr. Vikas Sharma
! date: 2026-11-26
! summary: Returns a [[KeyValue_]] built from a `String` key and a real
!   matrix
!
! Returns a [[KeyValue_]] with key `Key` and value `Value`.
! The shape of `Ans%Value` is the shape of `Value`.
! The result has `DataType` equal to `Real_Rank_2`.
!
! See also: [[Constructor1]], [[Initiate6]]

INTERFACE
MODULE PURE FUNCTION Constructor6( Key, Value ) RESULT( Ans )
  TYPE( keyValue_ ) :: Ans
  !! the new object
  TYPE( String ), INTENT( IN ) :: Key
  !! the key
  REAL( DFP ), INTENT( IN ) :: Value( :, : )
  !! the real matrix to store
END FUNCTION Constructor6
END INTERFACE

!----------------------------------------------------------------------------
!                                                                  KeyValue
!----------------------------------------------------------------------------

!> author: Dr. Vikas Sharma
! date: 2026-11-26
! summary: Returns a [[KeyValue_]] built from a character key and an
!   integer
!
! Returns a [[KeyValue_]] with key `Key` and value `Value`.
! `Ans%Value` has shape `[1,1]`.
! The result has `DataType` equal to `Int_Rank_0`.
! The function is elemental, so it also accepts arrays of keys and values.
!
! See also: [[Constructor1]], [[Initiate7]]

INTERFACE
MODULE ELEMENTAL FUNCTION Constructor7( Key, Value ) RESULT( Ans )
  TYPE( keyValue_ ) :: Ans
  !! the new object
  CHARACTER( LEN = * ), INTENT( IN ) :: Key
  !! the key
  INTEGER( I4B ), INTENT( IN ) :: Value
  !! the integer to store
END FUNCTION Constructor7
END INTERFACE

!----------------------------------------------------------------------------
!                                                                  KeyValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Returns a [[KeyValue_]] built from a `String` key and an
!   integer
!
! Returns a [[KeyValue_]] with key `Key` and value `Value`.
! `Ans%Value` has shape `[1,1]`.
! The result has `DataType` equal to `Int_Rank_0`.
! The function is elemental, so it also accepts arrays of keys and values.
!
! Examples
!
! - [test 1](|base|KeyValue/examples/KeyValue_test_1.F90)
!
! See also: [[Constructor7]], [[Initiate8]]

INTERFACE
MODULE ELEMENTAL FUNCTION Constructor8( Key, Value ) RESULT( Ans )
  TYPE( keyValue_ ) :: Ans
  !! the new object
  TYPE( String ), INTENT( IN ) :: Key
  !! the key
  INTEGER( I4B ), INTENT( IN ) :: Value
  !! the integer to store
END FUNCTION Constructor8
END INTERFACE

!----------------------------------------------------------------------------
!                                                                  KeyValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Returns a [[KeyValue_]] built from a character key and an
!   integer vector
!
! Returns a [[KeyValue_]] with key `Key` and value `Value`.
! The function stores the vector as one column of real numbers.
! The shape of `Ans%Value` is `[SIZE(Value), 1]`.
! The result has `DataType` equal to `Int_Rank_1`.
!
! Examples
!
! - [test 1](|base|KeyValue/examples/KeyValue_test_1.F90)
!
! See also: [[Constructor7]], [[Initiate9]]

INTERFACE
MODULE PURE FUNCTION Constructor9( Key, Value ) RESULT( Ans )
  TYPE( keyValue_ ) :: Ans
  !! the new object
  CHARACTER( LEN = * ), INTENT( IN ) :: Key
  !! the key
  INTEGER( I4B ), INTENT( IN ) :: Value( : )
  !! the integer vector to store
END FUNCTION Constructor9
END INTERFACE

!----------------------------------------------------------------------------
!                                                                  KeyValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Returns a [[KeyValue_]] built from a `String` key and an
!   integer vector
!
! Returns a [[KeyValue_]] with key `Key` and value `Value`.
! The function stores the vector as one column of real numbers.
! The shape of `Ans%Value` is `[SIZE(Value), 1]`.
! The result has `DataType` equal to `Int_Rank_1`.
!
! Examples
!
! - [test 1](|base|KeyValue/examples/KeyValue_test_1.F90)
!
! See also: [[Constructor9]], [[Initiate10]]

INTERFACE
MODULE PURE FUNCTION Constructor10( Key, Value ) RESULT( Ans )
  TYPE( keyValue_ ) :: Ans
  !! the new object
  TYPE( String ), INTENT( IN ) :: Key
  !! the key
  INTEGER( I4B ), INTENT( IN ) :: Value( : )
  !! the integer vector to store
END FUNCTION Constructor10
END INTERFACE

!----------------------------------------------------------------------------
!                                                                  KeyValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Returns a [[KeyValue_]] built from a character key and an
!   integer matrix
!
! Returns a [[KeyValue_]] with key `Key` and value `Value`.
! The function converts `Value` to real numbers.
! The shape of `Ans%Value` is the shape of `Value`.
! The result has `DataType` equal to `Int_Rank_2`.
!
! Examples
!
! - [test 1](|base|KeyValue/examples/KeyValue_test_1.F90)
!
! See also: [[Constructor7]], [[Initiate11]]

INTERFACE
MODULE PURE FUNCTION Constructor11( Key, Value ) RESULT( Ans )
  TYPE( keyValue_ ) :: Ans
  !! the new object
  CHARACTER( LEN = * ), INTENT( IN ) :: Key
  !! the key
  INTEGER( I4B ), INTENT( IN ) :: Value( :, : )
  !! the integer matrix to store
END FUNCTION Constructor11
END INTERFACE

!----------------------------------------------------------------------------
!                                                                  KeyValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Returns a [[KeyValue_]] built from a `String` key and an
!   integer matrix
!
! Returns a [[KeyValue_]] with key `Key` and value `Value`.
! The function converts `Value` to real numbers.
! The shape of `Ans%Value` is the shape of `Value`.
! The result has `DataType` equal to `Int_Rank_2`.
!
! Examples
!
! - [test 1](|base|KeyValue/examples/KeyValue_test_1.F90)
!
! See also: [[Constructor11]], [[Initiate12]]

INTERFACE
MODULE PURE FUNCTION Constructor12( Key, Value ) RESULT( Ans )
  TYPE( keyValue_ ) :: Ans
  !! the new object
  TYPE( String ), INTENT( IN ) :: Key
  !! the key
  INTEGER( I4B ), INTENT( IN ) :: Value( :, : )
  !! the integer matrix to store
END FUNCTION Constructor12
END INTERFACE

INTERFACE KeyValue
  MODULE PROCEDURE Constructor1, Constructor2, Constructor3, &
    & Constructor4, Constructor5, Constructor6, Constructor7, &
    & Constructor8, Constructor9, Constructor10, Constructor11, &
    & Constructor12
END INTERFACE KeyValue

PUBLIC :: KeyValue


!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Tests if an array of [[KeyValue_]] has a `String` key
!
! Returns `.TRUE.` if some entry of `obj` has the key `Key`.
! It returns `.FALSE.` if no entry has that key.
! It is called with the operator `obj .CONTAINS. Key`.
!
! Examples
!
! - [test 1](|base|KeyValue/examples/IndexOf_test_1.F90)
!
! See also: [[KeyValue_Method:Contains1]], [[KeyValue_Method:Present2]]

INTERFACE
MODULE PURE FUNCTION Contains2( obj, Key ) RESULT( Ans )
  TYPE( KeyValue_ ), INTENT( IN ) :: obj( : )
  !! the entries to search
  TYPE( String ), INTENT( IN ) :: Key
  !! the key to look for
  LOGICAL( LGT ) :: Ans
  !! `.TRUE.` if the key is found
END FUNCTION Contains2
END INTERFACE

INTERFACE OPERATOR( .CONTAINS. )
  MODULE PROCEDURE Present1, Present2, Contains1, Contains2
END INTERFACE OPERATOR( .CONTAINS. )

PUBLIC :: OPERATOR( .CONTAINS. )

!----------------------------------------------------------------------------
!                                               KeyValue_Pointer@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Returns a pointer to a new [[KeyValue_]] built from a character
!   key and a real scalar
!
! Allocates a new [[KeyValue_]] and returns a pointer to it.
! The new object has key `Key` and value `Value`.
! Its `DataType` is `Real_Rank_0`.
! The generic name is `KeyValue_Pointer`.
!
! @warning
! The submodule `KeyValue_Method@Constructor.F90` comments out the code
! of this function. Calling it fails at link time.
! @endwarning
!
! See also: [[Constructor1]], [[Initiate1]]

INTERFACE
MODULE FUNCTION Constructor_1( Key, Value ) RESULT( Ans )
  CLASS( keyValue_ ), POINTER :: Ans
  !! pointer to the new object
  CHARACTER( LEN = * ), INTENT( IN ) :: Key
  !! the key
  REAL( DFP ), INTENT( IN ) :: Value
  !! the real scalar to store
END FUNCTION Constructor_1
END INTERFACE

!----------------------------------------------------------------------------
!                                               KeyValue_Pointer@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Returns a pointer to a new [[KeyValue_]] built from a `String`
!   key and a real scalar
!
! Allocates a new [[KeyValue_]] and returns a pointer to it.
! The new object has key `Key` and value `Value`.
! Its `DataType` is `Real_Rank_0`.
!
! @warning
! The submodule `KeyValue_Method@Constructor.F90` comments out the code
! of this function. Calling it fails at link time.
! @endwarning
!
! See also: [[Constructor_1]], [[Initiate2]]

INTERFACE
MODULE FUNCTION Constructor_2( Key, Value ) RESULT( Ans )
  CLASS( keyValue_ ), POINTER :: Ans
  !! pointer to the new object
  TYPE( String ), INTENT( IN ) :: Key
  !! the key
  REAL( DFP ), INTENT( IN ) :: Value
  !! the real scalar to store
END FUNCTION Constructor_2
END INTERFACE

!----------------------------------------------------------------------------
!                                               KeyValue_Pointer@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Returns a pointer to a new [[KeyValue_]] built from a character
!   key and a real vector
!
! Allocates a new [[KeyValue_]] and returns a pointer to it.
! The new object has key `Key` and value `Value`.
! The vector becomes one column.
! The shape of `Ans%Value` is `[SIZE(Value), 1]`.
! Its `DataType` is `Real_Rank_1`.
!
! @warning
! The submodule `KeyValue_Method@Constructor.F90` comments out the code
! of this function. Calling it fails at link time.
! @endwarning
!
! See also: [[Constructor_1]], [[Initiate3]]

INTERFACE
MODULE FUNCTION Constructor_3( Key, Value ) RESULT( Ans )
  CLASS( keyValue_ ), POINTER :: Ans
  !! pointer to the new object
  CHARACTER( LEN = * ), INTENT( IN ) :: Key
  !! the key
  REAL( DFP ), INTENT( IN ) :: Value( : )
  !! the real vector to store
END FUNCTION Constructor_3
END INTERFACE

!----------------------------------------------------------------------------
!                                               KeyValue_Pointer@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Returns a pointer to a new [[KeyValue_]] built from a `String`
!   key and a real vector
!
! Allocates a new [[KeyValue_]] and returns a pointer to it.
! The new object has key `Key` and value `Value`.
! The vector becomes one column.
! The shape of `Ans%Value` is `[SIZE(Value), 1]`.
! Its `DataType` is `Real_Rank_1`.
!
! @warning
! The submodule `KeyValue_Method@Constructor.F90` comments out the code
! of this function. Calling it fails at link time.
! @endwarning
!
! See also: [[Constructor_3]], [[Initiate4]]

INTERFACE
MODULE FUNCTION Constructor_4( Key, Value ) RESULT( Ans )
  CLASS( keyValue_ ), POINTER :: Ans
  !! pointer to the new object
  TYPE( String ), INTENT( IN ) :: Key
  !! the key
  REAL( DFP ), INTENT( IN ) :: Value( : )
  !! the real vector to store
END FUNCTION Constructor_4
END INTERFACE

!----------------------------------------------------------------------------
!                                               KeyValue_Pointer@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Returns a pointer to a new [[KeyValue_]] built from a character
!   key and a real matrix
!
! Allocates a new [[KeyValue_]] and returns a pointer to it.
! The new object has key `Key` and value `Value`.
! The shape of `Ans%Value` is the shape of `Value`.
! Its `DataType` is `Real_Rank_2`.
!
! @warning
! The submodule `KeyValue_Method@Constructor.F90` comments out the code
! of this function. Calling it fails at link time.
! @endwarning
!
! See also: [[Constructor_1]], [[Initiate5]]

INTERFACE
MODULE FUNCTION Constructor_5( Key, Value ) RESULT( Ans )
  CLASS( keyValue_ ), POINTER :: Ans
  !! pointer to the new object
  CHARACTER( LEN = * ), INTENT( IN ) :: Key
  !! the key
  REAL( DFP ), INTENT( IN ) :: Value( :, : )
  !! the real matrix to store
END FUNCTION Constructor_5
END INTERFACE

!----------------------------------------------------------------------------
!                                               KeyValue_Pointer@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Returns a pointer to a new [[KeyValue_]] built from a `String`
!   key and a real matrix
!
! Allocates a new [[KeyValue_]] and returns a pointer to it.
! The new object has key `Key` and value `Value`.
! The shape of `Ans%Value` is the shape of `Value`.
! Its `DataType` is `Real_Rank_2`.
!
! @warning
! The submodule `KeyValue_Method@Constructor.F90` comments out the code
! of this function. Calling it fails at link time.
! @endwarning
!
! See also: [[Constructor_5]], [[Initiate6]]

INTERFACE
MODULE FUNCTION Constructor_6( Key, Value ) RESULT( Ans )
  CLASS( keyValue_ ), POINTER :: Ans
  !! pointer to the new object
  TYPE( String ), INTENT( IN ) :: Key
  !! the key
  REAL( DFP ), INTENT( IN ) :: Value( :, : )
  !! the real matrix to store
END FUNCTION Constructor_6
END INTERFACE

!----------------------------------------------------------------------------
!                                               KeyValue_Pointer@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Returns a pointer to a new [[KeyValue_]] built from a character
!   key and an integer
!
! Allocates a new [[KeyValue_]] and returns a pointer to it.
! The new object has key `Key` and value `Value`.
! The shape of `Ans%Value` is `[1,1]`.
! Its `DataType` is `Int_Rank_0`.
!
! @warning
! The submodule `KeyValue_Method@Constructor.F90` comments out the code
! of this function. Calling it fails at link time.
! @endwarning
!
! See also: [[Constructor_1]], [[Initiate7]]

INTERFACE
MODULE FUNCTION Constructor_7( Key, Value ) RESULT( Ans )
  CLASS( keyValue_ ), POINTER :: Ans
  !! pointer to the new object
  CHARACTER( LEN = * ), INTENT( IN ) :: Key
  !! the key
  INTEGER( I4B ), INTENT( IN ) :: Value
  !! the integer to store
END FUNCTION Constructor_7
END INTERFACE

!----------------------------------------------------------------------------
!                                               KeyValue_Pointer@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Returns a pointer to a new [[KeyValue_]] built from a `String`
!   key and an integer
!
! Allocates a new [[KeyValue_]] and returns a pointer to it.
! The new object has key `Key` and value `Value`.
! The shape of `Ans%Value` is `[1,1]`.
! Its `DataType` is `Int_Rank_0`.
!
! @warning
! The submodule `KeyValue_Method@Constructor.F90` comments out the code
! of this function. Calling it fails at link time.
! @endwarning
!
! See also: [[Constructor_7]], [[Initiate8]]

INTERFACE
MODULE FUNCTION Constructor_8( Key, Value ) RESULT( Ans )
  CLASS( keyValue_ ), POINTER :: Ans
  !! pointer to the new object
  TYPE( String ), INTENT( IN ) :: Key
  !! the key
  INTEGER( I4B ), INTENT( IN ) :: Value
  !! the integer to store
END FUNCTION Constructor_8
END INTERFACE

!----------------------------------------------------------------------------
!                                               KeyValue_Pointer@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Returns a pointer to a new [[KeyValue_]] built from a character
!   key and an integer vector
!
! Allocates a new [[KeyValue_]] and returns a pointer to it.
! The new object has key `Key` and value `Value`.
! The vector becomes one column.
! The shape of `Ans%Value` is `[SIZE(Value), 1]`.
! Its `DataType` is `Int_Rank_1`.
!
! @warning
! The submodule `KeyValue_Method@Constructor.F90` comments out the code
! of this function. Calling it fails at link time.
! @endwarning
!
! See also: [[Constructor_7]], [[Initiate9]]

INTERFACE
MODULE FUNCTION Constructor_9( Key, Value ) RESULT( Ans )
  CLASS( keyValue_ ), POINTER :: Ans
  !! pointer to the new object
  CHARACTER( LEN = * ), INTENT( IN ) :: Key
  !! the key
  INTEGER( I4B ), INTENT( IN ) :: Value( : )
  !! the integer vector to store
END FUNCTION Constructor_9
END INTERFACE

!----------------------------------------------------------------------------
!                                               KeyValue_Pointer@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Returns a pointer to a new [[KeyValue_]] built from a `String`
!   key and an integer vector
!
! Allocates a new [[KeyValue_]] and returns a pointer to it.
! The new object has key `Key` and value `Value`.
! The vector becomes one column.
! The shape of `Ans%Value` is `[SIZE(Value), 1]`.
! Its `DataType` is `Int_Rank_1`.
!
! @warning
! The submodule `KeyValue_Method@Constructor.F90` comments out the code
! of this function. Calling it fails at link time.
! @endwarning
!
! See also: [[Constructor_9]], [[Initiate10]]

INTERFACE
MODULE FUNCTION Constructor_10( Key, Value ) RESULT( Ans )
  CLASS( keyValue_ ), POINTER :: Ans
  !! pointer to the new object
  TYPE( String ), INTENT( IN ) :: Key
  !! the key
  INTEGER( I4B ), INTENT( IN ) :: Value( : )
  !! the integer vector to store
END FUNCTION Constructor_10
END INTERFACE

!----------------------------------------------------------------------------
!                                               KeyValue_Pointer@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Returns a pointer to a new [[KeyValue_]] built from a character
!   key and an integer matrix
!
! Allocates a new [[KeyValue_]] and returns a pointer to it.
! The new object has key `Key` and value `Value`.
! The shape of `Ans%Value` is the shape of `Value`.
! Its `DataType` is `Int_Rank_2`.
!
! @warning
! The submodule `KeyValue_Method@Constructor.F90` comments out the code
! of this function. Calling it fails at link time.
! @endwarning
!
! See also: [[Constructor_7]], [[Initiate11]]

INTERFACE
MODULE FUNCTION Constructor_11( Key, Value ) RESULT( Ans )
  CLASS( keyValue_ ), POINTER :: Ans
  !! pointer to the new object
  CHARACTER( LEN = * ), INTENT( IN ) :: Key
  !! the key
  INTEGER( I4B ), INTENT( IN ) :: Value( :, : )
  !! the integer matrix to store
END FUNCTION Constructor_11
END INTERFACE

!----------------------------------------------------------------------------
!                                               KeyValue_Pointer@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Returns a pointer to a new [[KeyValue_]] built from a `String`
!   key and an integer matrix
!
! Allocates a new [[KeyValue_]] and returns a pointer to it.
! The new object has key `Key` and value `Value`.
! The shape of `Ans%Value` is the shape of `Value`.
! Its `DataType` is `Int_Rank_2`.
!
! @warning
! The submodule `KeyValue_Method@Constructor.F90` comments out the code
! of this function. Calling it fails at link time.
! @endwarning
!
! See also: [[Constructor_11]], [[Initiate12]]

INTERFACE
MODULE FUNCTION Constructor_12( Key, Value ) RESULT( Ans )
  CLASS( keyValue_ ), POINTER :: Ans
  !! pointer to the new object
  TYPE( String ), INTENT( IN ) :: Key
  !! the key
  INTEGER( I4B ), INTENT( IN ) :: Value( :, : )
  !! the integer matrix to store
END FUNCTION Constructor_12
END INTERFACE

INTERFACE KeyValue_Pointer
  MODULE PROCEDURE Constructor_1, Constructor_2, Constructor_3, &
    & Constructor_4, Constructor_5, Constructor_6, Constructor_7, &
    & Constructor_8, Constructor_9, Constructor_10, Constructor_11, &
    & Constructor_12
END INTERFACE KeyValue_Pointer

PUBLIC :: KeyValue_Pointer

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Displays the key and the value of a [[KeyValue_]]
!
! Prints `msg` first, unless it is empty.
! Then it prints the data kind, the key and the value.
! The data kind is `Rank0`, `Rank1` or `Rank2`.
! If the value is not allocated, it prints only the data kind and the key.
! The generic name is `Display`.
!
! See also: [[mp_display]]

INTERFACE
MODULE SUBROUTINE keyvalue_display( obj, msg, UnitNo )
  CLASS( keyValue_ ), INTENT( IN ) :: obj
  !! the object to display
  CHARACTER( LEN = * ), INTENT( IN ) :: msg
  !! message printed before the object
  INTEGER( I4B ), INTENT( IN ), OPTIONAL :: UnitNo
  !! unit number to write to; default is the standard output
END SUBROUTINE keyvalue_display
END INTERFACE

!----------------------------------------------------------------------------
!                                                                     Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Displays every [[KeyValue_]] of an array
!
! Displays each element of `obj` in order, with the same `msg`.
! A blank line comes before the first element and after each element.
! The generic name is `Display`.
!
! See also: [[keyvalue_display]]

INTERFACE
MODULE SUBROUTINE mp_display( obj, msg, unitno )
  TYPE( keyvalue_ ), INTENT( IN ) :: obj( : )
  !! the objects to display
  CHARACTER( LEN = * ), INTENT( IN ) :: msg
  !! message printed before each object
  INTEGER( I4B ), INTENT( IN ), OPTIONAL :: UnitNo
  !! unit number to write to; default is the standard output
END SUBROUTINE mp_display
END INTERFACE

!> Generic subroutine to display content of [[keyvalue_]]
INTERFACE Display
  MODULE PROCEDURE keyvalue_display, mp_display
END INTERFACE Display

PUBLIC :: Display

!----------------------------------------------------------------------------
!                                                                     Equal
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Tests if the key of a [[KeyValue_]] equals a character string
!
! Returns `.TRUE.` if `obj%Key` equals `Key`.
! The function is elemental, so `obj` can be an array.
! It is called with the operator `obj .EQ. Key`.
!
! Examples
!
! - [test 1](|base|KeyValue/examples/IndexOf_test_1.F90)
!
! See also: [[KeyValue_Method:Equal2]]

INTERFACE
MODULE ELEMENTAL FUNCTION Equal1( obj, Key ) RESULT( Ans )
  CLASS( KeyValue_ ), INTENT( IN ) :: obj
  !! the object whose key is tested
  CHARACTER( LEN = * ), INTENT( IN ) :: Key
  !! the key to compare with
  LOGICAL( LGT ) :: Ans
  !! `.TRUE.` if the keys are equal
END FUNCTION Equal1
END INTERFACE

!----------------------------------------------------------------------------
!                                                                     Equal
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Tests if a character string equals the key of a [[KeyValue_]]
!
! Returns `.TRUE.` if `obj%Key` equals `Key`.
! The function is elemental, so `obj` can be an array.
! It is called with the operator `Key .EQ. obj`.
!
! See also: [[KeyValue_Method:Equal1]]

INTERFACE
MODULE ELEMENTAL FUNCTION Equal2( Key, obj ) RESULT( Ans )
  CLASS( KeyValue_ ), INTENT( IN ) :: obj
  !! the object whose key is tested
  CHARACTER( LEN = * ), INTENT( IN ) :: Key
  !! the key to compare with
  LOGICAL( LGT ) :: Ans
  !! `.TRUE.` if the keys are equal
END FUNCTION Equal2
END INTERFACE

!----------------------------------------------------------------------------
!                                                                     Equal
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Tests if the key of a [[KeyValue_]] equals a `String`
!
! Returns `.TRUE.` if `obj%Key` equals `Key`.
! The function is elemental, so `obj` can be an array.
! It is called with the operator `obj .EQ. Key`.
!
! See also: [[KeyValue_Method:Equal1]]

INTERFACE
MODULE ELEMENTAL FUNCTION Equal3( obj, Key ) RESULT( Ans )
  CLASS( KeyValue_ ), INTENT( IN ) :: obj
  !! the object whose key is tested
  TYPE( String ), INTENT( IN ) :: Key
  !! the key to compare with
  LOGICAL( LGT ) :: Ans
  !! `.TRUE.` if the keys are equal
END FUNCTION Equal3
END INTERFACE

!----------------------------------------------------------------------------
!                                                                     Equal
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Tests if a `String` equals the key of a [[KeyValue_]]
!
! Returns `.TRUE.` if `obj%Key` equals `Key`.
! The function is elemental, so `obj` can be an array.
! It is called with the operator `Key .EQ. obj`.
!
! See also: [[KeyValue_Method:Equal3]]

INTERFACE
MODULE ELEMENTAL FUNCTION Equal4( Key, obj ) RESULT( Ans )
  CLASS( KeyValue_ ), INTENT( IN ) :: obj
  !! the object whose key is tested
  TYPE( String ), INTENT( IN ) :: Key
  !! the key to compare with
  LOGICAL( LGT ) :: Ans
  !! `.TRUE.` if the keys are equal
END FUNCTION Equal4
END INTERFACE

INTERFACE OPERATOR( .EQ. )
  MODULE PROCEDURE Equal1, Equal2, Equal3, Equal4
END INTERFACE OPERATOR( .EQ. )

PUBLIC :: OPERATOR( .EQ. )

!----------------------------------------------------------------------------
!                                                             Deallocate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Frees the value stored in a [[KeyValue_]]
!
! Deallocates `obj%Value` if it is allocated.
! The key stays unchanged.
! The generic name is `Deallocate`.
!
! Examples
!
! - [test 1](|base|KeyValue/examples/Append_test_1.F90)

INTERFACE
MODULE PURE SUBROUTINE keyvalue_deallocate( obj )
  CLASS( KeyValue_ ), INTENT( INOUT ) :: obj
  !! the object whose value is freed
END SUBROUTINE keyvalue_deallocate
END INTERFACE

INTERFACE Deallocate
  MODULE PROCEDURE keyvalue_deallocate
END INTERFACE Deallocate

PUBLIC :: Deallocate



!----------------------------------------------------------------------------
!                                                                   setValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Sets the value of a [[KeyValue_]] to a real scalar
!
! Replaces the value stored in `obj` by the real scalar `Value`.
! The key stays unchanged.
! The generic names are `SetValue` and the assignment `obj = Value`.
!
! Examples
!
! - [test 1](|base|KeyValue/examples/SetValue_test_1.F90)
!
! See also: [[KeyValue_Method:SetValue2]]

INTERFACE
MODULE PURE SUBROUTINE SetValue1( obj, Value )
  CLASS( keyValue_ ), INTENT( INOUT ) :: obj
  !! the object whose value is set
  REAL( DFP ), INTENT( IN ) :: Value
  !! the real scalar value
END SUBROUTINE SetValue1
END INTERFACE

!----------------------------------------------------------------------------
!                                                                   setValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Sets the value of a [[KeyValue_]] to a real vector
!
! Replaces the value stored in `obj` by the real vector `Value`.
! The key stays unchanged.
! The generic names are `SetValue` and the assignment `obj = Value`.
!
! Examples
!
! - [test 1](|base|KeyValue/examples/SetValue_test_1.F90)
!
! See also: [[KeyValue_Method:SetValue1]]

INTERFACE
MODULE PURE SUBROUTINE SetValue2( obj, Value )
  CLASS( keyValue_ ), INTENT( INOUT ) :: obj
  !! the object whose value is set
  REAL( DFP ), INTENT( IN ) :: Value( : )
  !! the real vector value
END SUBROUTINE SetValue2
END INTERFACE

!----------------------------------------------------------------------------
!                                                                   setValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Sets the value of a [[KeyValue_]] to a real matrix
!
! Replaces the value stored in `obj` by the real matrix `Value`.
! The key stays unchanged.
! The generic names are `SetValue` and the assignment `obj = Value`.
!
! Examples
!
! - [test 1](|base|KeyValue/examples/SetValue_test_1.F90)
!
! See also: [[KeyValue_Method:SetValue1]]

INTERFACE
MODULE PURE SUBROUTINE SetValue3( obj, Value )
  CLASS( keyValue_ ), INTENT( INOUT ) :: obj
  !! the object whose value is set
  REAL( DFP ), INTENT( IN ) :: Value( :, : )
  !! the real matrix value
END SUBROUTINE SetValue3
END INTERFACE

!----------------------------------------------------------------------------
!                                                                   setValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Sets the value of a [[KeyValue_]] to an integer scalar
!
! Replaces the value stored in `obj` by the integer scalar `Value`.
! The key stays unchanged.
! The generic names are `SetValue` and the assignment `obj = Value`.
!
! Examples
!
! - [test 1](|base|KeyValue/examples/SetValue_test_1.F90)
!
! See also: [[KeyValue_Method:SetValue1]]

INTERFACE
MODULE PURE SUBROUTINE SetValue4( obj, Value )
  CLASS( keyValue_ ), INTENT( INOUT ) :: obj
  !! the object whose value is set
  INTEGER( I4B ), INTENT( IN ) :: Value
  !! the integer scalar value
END SUBROUTINE SetValue4
END INTERFACE

!----------------------------------------------------------------------------
!                                                                   setValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Sets the value of a [[KeyValue_]] to an integer vector
!
! Replaces the value stored in `obj` by the integer vector `Value`.
! The key stays unchanged.
! The generic names are `SetValue` and the assignment `obj = Value`.
!
! Examples
!
! - [test 1](|base|KeyValue/examples/SetValue_test_1.F90)
!
! See also: [[KeyValue_Method:SetValue1]]

INTERFACE
MODULE PURE SUBROUTINE SetValue5( obj, Value )
  CLASS( keyValue_ ), INTENT( INOUT ) :: obj
  !! the object whose value is set
  INTEGER( I4B ), INTENT( IN ) :: Value( : )
  !! the integer vector value
END SUBROUTINE SetValue5
END INTERFACE

!----------------------------------------------------------------------------
!                                                                   setValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Sets the value of a [[KeyValue_]] to an integer matrix
!
! Replaces the value stored in `obj` by the integer matrix `Value`.
! The key stays unchanged.
! The generic names are `SetValue` and the assignment `obj = Value`.
!
! Examples
!
! - [test 1](|base|KeyValue/examples/SetValue_test_1.F90)
!
! See also: [[KeyValue_Method:SetValue1]]

INTERFACE
MODULE PURE SUBROUTINE SetValue6( obj, Value )
  CLASS( keyValue_ ), INTENT( INOUT ) :: obj
  !! the object whose value is set
  INTEGER( I4B ), INTENT( IN ) :: Value( :, : )
  !! the integer matrix value
END SUBROUTINE SetValue6
END INTERFACE

!> Generic subroutine to set values in [[keyvalue_]]
INTERFACE setValue
  MODULE PROCEDURE SetValue1, SetValue2, SetValue3, SetValue4, &
    & SetValue5, SetValue6
END INTERFACE setValue

PUBLIC :: setValue

INTERFACE ASSIGNMENT( = )
  MODULE PROCEDURE SetValue1, SetValue2, SetValue3, SetValue4, &
    & SetValue5, SetValue6
END INTERFACE ASSIGNMENT( = )

PUBLIC :: ASSIGNMENT( = )

!----------------------------------------------------------------------------
!                                                                   setValue
!----------------------------------------------------------------------------

!> author: Dr. Vikas Sharma
! date: 2026-11-26
! summary: Sets the key of a [[KeyValue_]] from a character string
!
! Sets the key of `obj` to `Key`.
! The value of `obj` stays unchanged.
! The generic names are `setKey` and the assignment `obj = Key`.
!
! Examples
!
! - [test 4](|base|KeyValue/examples/SetValue_test_1.F90)
!
! See also: [[KeyValue_Method:setKey2]]

INTERFACE
MODULE PURE SUBROUTINE setKey1( obj, Key )
  CLASS( KeyValue_ ), INTENT( INOUT ) :: obj
  !! the object whose key is set
  CHARACTER( LEN = * ), INTENT( IN ) :: Key
  !! the new key
END SUBROUTINE setKey1
END INTERFACE

!----------------------------------------------------------------------------
!                                                                   setValue
!----------------------------------------------------------------------------

!> author: Dr. Vikas Sharma
! date: 2026-11-26
! summary: Sets the key of a [[KeyValue_]] from a `String`
!
! Sets the key of `obj` to `Key`.
! The value of `obj` stays unchanged.
! The generic names are `setKey` and the assignment `obj = Key`.

INTERFACE
MODULE PURE SUBROUTINE setKey2( obj, Key )
  CLASS( KeyValue_ ), INTENT( INOUT ) :: obj
  !! the object whose key is set
  TYPE( String ), INTENT( IN ) :: Key
  !! the new key
END SUBROUTINE setKey2
END INTERFACE

!> Generic subroutine to set key in [[keyvalue_]]
INTERFACE setKey
  MODULE PROCEDURE setKey1, setKey2
END INTERFACE setKey

PUBLIC :: setKey

INTERFACE ASSIGNMENT( = )
  MODULE PROCEDURE setKey1, setKey2
END INTERFACE ASSIGNMENT( = )

!----------------------------------------------------------------------------
!                                                                    Append
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Appends a [[KeyValue_]] to an array of [[KeyValue_]]
!
! Adds `KeyValobj` to the array `obj`.
!
! 1. If `obj` is not allocated, it is allocated with one entry.
! 2. If an entry of `obj` has the same key, `KeyValobj` replaces it.
! 3. Otherwise `obj` grows by one and `KeyValobj` is the last entry.
!
! Examples
!
! - [test 1](|base|KeyValue/examples/Append_test_1.F90)

INTERFACE
MODULE PURE SUBROUTINE keyvalue_append( obj, KeyValobj )
  TYPE( KeyValue_ ), ALLOCATABLE, INTENT( INOUT ) :: obj( : )
  !! the array of entries, allocated or grown by the routine
  TYPE( KeyValue_), INTENT( IN ) :: KeyValobj
  !! the entry to add
END SUBROUTINE keyvalue_append
END INTERFACE

INTERFACE Append
  MODULE PROCEDURE keyvalue_append
END INTERFACE Append

PUBLIC :: Append


!----------------------------------------------------------------------------
!                                                                    getKey
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Gets the key of a [[KeyValue_]] as a character string
!
! Copies the key of `obj` into `Key`.
! The generic names are `getKey` and the assignment `Key = obj`.
!
! @note
! `Key` must be long enough for the key.
! A longer key is cut to the length of `Key`.
! @endnote
!
! Examples
!
! - [test 1](|base|KeyValue/examples/GetValue_test_1.F90)
!
! See also: [[KeyValue_Method:getKey2]]

INTERFACE
MODULE PURE SUBROUTINE getKey1( Key, obj )
  CLASS( KeyValue_ ), INTENT( IN ) :: obj
  !! the object to read
  CHARACTER( LEN = * ), INTENT( INOUT ) :: Key
  !! the key of `obj`
END SUBROUTINE getKey1
END INTERFACE

!----------------------------------------------------------------------------
!                                                                    getKey
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Gets the key of a [[KeyValue_]] as a `String`
!
! Copies the key of `obj` into `Key`.
! The generic names are `getKey` and the assignment `Key = obj`.
!
! Examples
!
! - [test 1](|base|KeyValue/examples/GetValue_test_1.F90)
!
! See also: [[KeyValue_Method:getKey1]]

INTERFACE
MODULE PURE SUBROUTINE getKey2( Key, obj )
  CLASS( KeyValue_ ), INTENT( IN ) :: obj
  !! the object to read
  TYPE( String ), INTENT( INOUT ) :: Key
  !! the key of `obj`
END SUBROUTINE getKey2
END INTERFACE

!> Generic subroutine to get key from [[keyvalue_]]
INTERFACE getKey
  MODULE PROCEDURE getKey1, getKey2
END INTERFACE getKey

PUBLIC :: getKey

INTERFACE ASSIGNMENT( = )
  MODULE PROCEDURE getKey1, getKey2
END INTERFACE ASSIGNMENT( = )

!----------------------------------------------------------------------------
!                                                                 getValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Gets the value of a [[KeyValue_]] as a real scalar
!
! Returns the first entry of the value of `obj` as a real number.
! The generic names are `getValue` and the assignment `Value = obj`.
!
! @note
! The value of `obj` must be allocated.
! @endnote
!
! Examples
!
! - [test 1](|base|KeyValue/examples/GetValue_test_1.F90)
!
! See also: [[KeyValue_Method:getValue2]]

INTERFACE
MODULE PURE SUBROUTINE getValue1( Value, obj )
  CLASS( keyValue_ ), INTENT( IN ) :: obj
  !! the object to read
  REAL( DFP ), INTENT( INOUT ) :: Value
  !! the real scalar
END SUBROUTINE getValue1
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 getValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Gets the value of a [[KeyValue_]] as a real vector
!
! Returns the first column of the value of `obj` as a real vector.
! `Value` is allocated with the size of that column.
! The generic names are `getValue` and the assignment `Value = obj`.
!
! @note
! The value of `obj` must be allocated.
! @endnote
!
! Examples
!
! - [test 1](|base|KeyValue/examples/GetValue_test_1.F90)
!
! See also: [[KeyValue_Method:getValue1]]

INTERFACE
MODULE PURE SUBROUTINE getValue2( Value, obj )
  CLASS( keyValue_ ), INTENT( IN ) :: obj
  !! the object to read
  REAL( DFP ), ALLOCATABLE, INTENT( INOUT ) :: Value( : )
  !! the real vector, allocated by the routine
END SUBROUTINE getValue2
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 getValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Gets the value of a [[KeyValue_]] as a real matrix
!
! Returns the whole value of `obj` as a real matrix.
! `Value` is allocated with the shape of the stored value.
! The generic names are `getValue` and the assignment `Value = obj`.
!
! @note
! The value of `obj` must be allocated.
! @endnote
!
! Examples
!
! - [test 1](|base|KeyValue/examples/GetValue_test_1.F90)
!
! See also: [[KeyValue_Method:getValue2]]

INTERFACE
MODULE PURE SUBROUTINE getValue3( Value, obj )
  CLASS( keyValue_ ), INTENT( IN ) :: obj
  !! the object to read
  REAL( DFP ), ALLOCATABLE, INTENT( INOUT ) :: Value( :, : )
  !! the real matrix, allocated by the routine
END SUBROUTINE getValue3
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 getValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Gets the value of a [[KeyValue_]] as an integer scalar
!
! Returns the first entry of the value of `obj` as an integer.
! The real entry is converted to an integer.
! The generic names are `getValue` and the assignment `Value = obj`.
!
! @note
! The value of `obj` must be allocated.
! @endnote
!
! Examples
!
! - [test 1](|base|KeyValue/examples/GetValue_test_1.F90)
!
! See also: [[KeyValue_Method:getValue1]]

INTERFACE
MODULE PURE SUBROUTINE getValue4( Value, obj )
  CLASS( keyValue_ ), INTENT( IN ) :: obj
  !! the object to read
  INTEGER( I4B ), INTENT( INOUT ) :: Value
  !! the integer scalar
END SUBROUTINE getValue4
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 getValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Gets the value of a [[KeyValue_]] as an integer vector
!
! Returns the first column of the value of `obj` as an integer vector.
! The real entries are converted to integers.
! `Value` is allocated with the size of that column.
! The generic names are `getValue` and the assignment `Value = obj`.
!
! @note
! The value of `obj` must be allocated.
! @endnote
!
! Examples
!
! - [test 1](|base|KeyValue/examples/GetValue_test_1.F90)
!
! See also: [[KeyValue_Method:getValue2]]

INTERFACE
MODULE PURE SUBROUTINE getValue5( Value, obj )
  CLASS( keyValue_ ), INTENT( IN ) :: obj
  !! the object to read
  INTEGER( I4B ), ALLOCATABLE, INTENT( INOUT ) :: Value( : )
  !! the integer vector, allocated by the routine
END SUBROUTINE getValue5
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 getValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Gets the value of a [[KeyValue_]] as an integer matrix
!
! Returns the whole value of `obj` as an integer matrix.
! The real entries are converted to integers.
! `Value` is allocated with the shape of the stored value.
! The generic names are `getValue` and the assignment `Value = obj`.
!
! @note
! The value of `obj` must be allocated.
! @endnote
!
! Examples
!
! - [test 1](|base|KeyValue/examples/GetValue_test_1.F90)
!
! See also: [[KeyValue_Method:getValue5]]

INTERFACE
MODULE PURE SUBROUTINE getValue6( Value, obj )
  CLASS( keyValue_ ), INTENT( IN ) :: obj
  !! the object to read
  INTEGER( I4B ), ALLOCATABLE, INTENT( INOUT ) :: Value( :, : )
  !! the integer matrix, allocated by the routine
END SUBROUTINE getValue6
END INTERFACE

!> Generic subroutine to get value from [[keyvalue_]]
INTERFACE getValue
  MODULE PROCEDURE getValue1, getValue2, getValue3, getValue4, &
    & getValue5, getValue6
END INTERFACE getValue

PUBLIC :: getValue

INTERFACE ASSIGNMENT( = )
  MODULE PROCEDURE getValue1, getValue2, getValue3, getValue4, &
    & getValue5, getValue6
END INTERFACE ASSIGNMENT( = )

!----------------------------------------------------------------------------
!                                                                      Index
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Returns the position of a character key in an array of
!   [[KeyValue_]]
!
! Returns the position of the first entry of `obj` whose key is `Key`.
! It returns 0 if no entry has that key.
! The generic names are `IndexOf` and the operator `obj .INDEX. Key`.
!
! Examples
!
! - [test 1](|base|KeyValue/examples/IndexOf_test_1.F90)
!
! See also: [[KeyValue_Method:Index2]]

INTERFACE
MODULE PURE FUNCTION Index1( obj, Key ) RESULT( Ans )
  TYPE( KeyValue_ ), INTENT( IN ) :: obj( : )
  !! the entries to search
  CHARACTER( LEN = * ), INTENT( IN ) :: Key
  !! the key to look for
  INTEGER( I4B ) :: Ans
  !! position of the key in `obj`, or 0 if not found
END FUNCTION Index1
END INTERFACE

!----------------------------------------------------------------------------
!                                                                      Index
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Returns the position of a `String` key in an array of [[KeyValue_]]
!
! Returns the position of the first entry of `obj` whose key is `Key`.
! It returns 0 if no entry has that key.
! The generic names are `IndexOf` and the operator `obj .INDEX. Key`.
!
! Examples
!
! - [test 1](|base|KeyValue/examples/IndexOf_test_1.F90)
!
! See also: [[KeyValue_Method:Index1]]

INTERFACE
MODULE PURE FUNCTION Index2( obj, Key ) RESULT( Ans )
  TYPE( KeyValue_ ), INTENT( IN ) :: obj( : )
  !! the entries to search
  TYPE( String ), INTENT( IN ) :: Key
  !! the key to look for
  INTEGER( I4B ) :: Ans
  !! position of the key in `obj`, or 0 if not found
END FUNCTION Index2
END INTERFACE

INTERFACE IndexOf
  MODULE PROCEDURE Index1, Index2
END INTERFACE IndexOf

PUBLIC :: IndexOf

INTERFACE OPERATOR( .INDEX. )
  MODULE PROCEDURE Index1, Index2
END INTERFACE OPERATOR( .INDEX. )

PUBLIC :: OPERATOR( .INDEX. )

!----------------------------------------------------------------------------
!                                                                     Present
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Tests if a character key is present in an array of [[KeyValue_]]
!
! Returns `.TRUE.` if some entry of `obj` has the key `Key`.
! It returns `.FALSE.` if no entry has that key.
! It is called with the operator `Key .CONTAINS. obj`.
!
! Examples
!
! - [test 1](|base|KeyValue/examples/IndexOf_test_1.F90)
!
! See also: [[KeyValue_Method:Present2]], [[KeyValue_Method:Contains1]]

INTERFACE
MODULE PURE FUNCTION Present1( Key, obj ) RESULT( Ans )
  TYPE( KeyValue_ ), INTENT( IN ) :: obj( : )
  !! the entries to search
  CHARACTER( LEN = * ), INTENT( IN ) :: Key
  !! the key to look for
  LOGICAL( LGT ) :: Ans
  !! `.TRUE.` if the key is found
END FUNCTION Present1
END INTERFACE

!----------------------------------------------------------------------------
!                                                                     Present
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Tests if a `String` key is present in an array of [[KeyValue_]]
!
! Returns `.TRUE.` if some entry of `obj` has the key `Key`.
! It returns `.FALSE.` if no entry has that key.
! It is called with the operator `Key .CONTAINS. obj`.
!
! Examples
!
! - [test 1](|base|KeyValue/examples/IndexOf_test_1.F90)
!
! See also: [[KeyValue_Method:Present1]], [[KeyValue_Method:Contains2]]

INTERFACE
MODULE PURE FUNCTION Present2( Key, obj ) RESULT( Ans )
  TYPE( KeyValue_ ), INTENT( IN ) :: obj( : )
  !! the entries to search
  TYPE( String ), INTENT( IN ) :: Key
  !! the key to look for
  LOGICAL( LGT ) :: Ans
  !! `.TRUE.` if the key is found
END FUNCTION Present2
END INTERFACE

!----------------------------------------------------------------------------
!                                                                   Contains
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Tests if an array of [[KeyValue_]] has a character key
!
! Returns `.TRUE.` if some entry of `obj` has the key `Key`.
! It returns `.FALSE.` if no entry has that key.
! It is called with the operator `obj .CONTAINS. Key`.
!
! Examples
!
! - [test 1](|base|KeyValue/examples/IndexOf_test_1.F90)
!
! See also: [[KeyValue_Method:Contains2]],
! [[KeyValue_Method:Present1]], [[KeyValue_Method:Index1]]

INTERFACE
MODULE PURE FUNCTION Contains1( obj, Key ) RESULT( Ans )
  TYPE( KeyValue_ ), INTENT( IN ) :: obj( : )
  !! the entries to search
  CHARACTER( LEN = * ), INTENT( IN ) :: Key
  !! the key to look for
  LOGICAL( LGT ) :: Ans
  !! `.TRUE.` if the key is found
END FUNCTION Contains1
END INTERFACE

!------------------------------------------------------------------------------
!                                                                     Contains2
!------------------------------------------------------------------------------
END MODULE KeyValue_Method