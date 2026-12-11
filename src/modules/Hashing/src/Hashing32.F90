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
! This code is taken from
!
! https://github.com/fortran-lang/stdlib/blob/master/src/stdlib_hash_32bit.fypp
!
! `FNV_1_HASH` and `FNV_1A_HASH` are translations to Fortran 2008 of the
! `FNV-1` and `FNV-1a` hash functions of Glenn Fowler, Landon Curt Noll,
! and Phong Vo, that has been released into the public domain.
!
! The Fortran stdlib has the MIT license
! (https://github.com/fortran-lang/stdlib/blob/master/LICENSE). Its
! copyright notice and permission notice below cover the code taken from
! the stdlib in this file and in its submodules.
!
! Copyright (c) 2019-2021 stdlib contributors
!
! Permission is hereby granted, free of charge, to any person obtaining a
! copy of this software and associated documentation files (the "Software"),
! to deal in the Software without restriction, including without limitation
! the rights to use, copy, modify, merge, publish, distribute, sublicense,
! and/or sell copies of the Software, and to permit persons to whom the
! Software is furnished to do so, subject to the following conditions:
!
! The above copyright notice and this permission notice shall be included in
! all copies or substantial portions of the Software.
!
! THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
! IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
! FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL
! THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
! LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING
! FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER
! DEALINGS IN THE SOFTWARE.

MODULE Hashing32

USE, INTRINSIC :: ISO_FORTRAN_ENV, ONLY: CHARACTER_STORAGE_SIZE
USE GlobalData, ONLY: I4B, LGT, dp, INT8, INT16, INT32, INT64
USE GlobalData, ONLY: BITS_INT8 => BIInt8, &
  & BYTES_INT16 => BYInt16, &
  & BYTES_INT32 => BYInt32, &
  & BYTES_INT64 => BYInt64
IMPLICIT NONE
PRIVATE

INTEGER(I4B), PARAMETER, PUBLIC :: INT_HASH = INT32
!! Integer kind of the output hash
INTEGER(INT32), PARAMETER :: POW32_OVER_PHI = INT(z'9E3779B9', INT32)
!! pow32_over_phi is the odd integer that most closely approximates
!! 2**32/phi, where phi is the golden ratio 1.618...
!! The kind is INT32, not I4B, because I4B is INT64 with USE_Int64.
INTEGER(I4B), PARAMETER :: BITS_CHAR = CHARACTER_STORAGE_SIZE
INTEGER(I4B), PARAMETER :: BYTES_CHAR = BITS_CHAR / BITS_INT8

! Dealing with different endians
LOGICAL(LGT), PARAMETER, PUBLIC :: little_endian = &
  & (1 == TRANSFER([1_INT8, 0_INT8], 0_INT16))

PUBLIC :: fibonacci_hash, odd_random_integer, universal_mult_hash
PUBLIC :: fnv_1_hash
PUBLIC :: fnv_1a_hash
PUBLIC :: nmhash32
PUBLIC :: nmhash32x
PUBLIC :: new_water_hash_seed
PUBLIC :: water_hash
PUBLIC :: new_nmhash32_seed
PUBLIC :: new_nmhash32x_seed

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-25
! summary: FNV-1 hash of an integer array or a character string
!
! Computes the 32 bit FNV-1 hash of `key`.
! The key is a rank 1 integer array or a character string.
!
! The hash starts from the FNV offset basis.
! For each byte of the key, it multiplies the hash by the FNV prime.
! Then it combines the byte with the hash by a bitwise exclusive or.
!
! The function reads integer and character keys byte by byte.
! The bytes follow the memory order of the machine.
!
! @note
! The result is a signed integer.
! Its bit pattern is the unsigned FNV value.
! @endnote
!
! Examples
!
! - [test 1](|base|Hashing/examples/fnv_1_hash_test_1.F90)
!
! See also: [[fnv_1a_hash]]

INTERFACE fnv_1_hash
  MODULE PURE FUNCTION Int8_fnv_1(key) RESULT(ans)
    INTEGER(INT8), INTENT(IN) :: key(:)
    !! key to hash, an array of 8 bit integers
    INTEGER(INT_HASH) :: ans
    !! hash value, a signed 32 bit integer
  END FUNCTION Int8_fnv_1

  MODULE PURE FUNCTION Int16_fnv_1(key) RESULT(ans)
    INTEGER(INT16), INTENT(IN) :: key(:)
    !! key to hash, an array of 16 bit integers
    INTEGER(INT_HASH) :: ans
    !! hash value, a signed 32 bit integer
  END FUNCTION Int16_fnv_1

  MODULE PURE FUNCTION Int32_fnv_1(key) RESULT(ans)
    INTEGER(INT32), INTENT(IN) :: key(:)
    !! key to hash, an array of 32 bit integers
    INTEGER(INT_HASH) :: ans
    !! hash value, a signed 32 bit integer
  END FUNCTION Int32_fnv_1

  MODULE PURE FUNCTION Int64_fnv_1(key) RESULT(ans)
    INTEGER(INT64), INTENT(IN) :: key(:)
    !! key to hash, an array of 64 bit integers
    INTEGER(INT_HASH) :: ans
    !! hash value, a signed 32 bit integer
  END FUNCTION Int64_fnv_1

  MODULE PURE FUNCTION Char_fnv_1(key) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: key
    !! key to hash, a character string
    INTEGER(INT_HASH) :: ans
    !! hash value, a signed 32 bit integer
  END FUNCTION Char_fnv_1
END INTERFACE fnv_1_hash

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-25
! summary: FNV-1a hash of an integer array or a character string
!
! Computes the 32 bit FNV-1a hash of `key`.
! The key is a rank 1 integer array or a character string.
!
! The hash starts from the FNV offset basis.
! For each byte of the key, it combines the byte with the hash by a
! bitwise exclusive or. Then it multiplies the hash by the FNV prime.
! This order differs from [[fnv_1_hash]].
!
! The function reads integer and character keys byte by byte.
! The bytes follow the memory order of the machine.
!
! @note
! The result is a signed integer.
! Its bit pattern is the unsigned FNV value.
! @endnote
!
! Examples
!
! - [test 1](|base|Hashing/examples/fnv_1a_hash_test_1.F90)
!
! See also: [[fnv_1_hash]]

INTERFACE fnv_1a_hash
  MODULE PURE FUNCTION Int8_fnv_1a(key) RESULT(ans)
    INTEGER(INT8), INTENT(IN) :: key(:)
    !! key to hash, an array of 8 bit integers
    INTEGER(INT_HASH) :: ans
    !! hash value, a signed 32 bit integer
  END FUNCTION Int8_fnv_1a

  MODULE PURE FUNCTION Int16_fnv_1a(key) RESULT(ans)
    INTEGER(INT16), INTENT(IN) :: key(:)
    !! key to hash, an array of 16 bit integers
    INTEGER(INT_HASH) :: ans
    !! hash value, a signed 32 bit integer
  END FUNCTION Int16_fnv_1a

  MODULE PURE FUNCTION Int32_fnv_1a(key) RESULT(ans)
    INTEGER(INT32), INTENT(IN) :: key(:)
    !! key to hash, an array of 32 bit integers
    INTEGER(INT_HASH) :: ans
    !! hash value, a signed 32 bit integer
  END FUNCTION Int32_fnv_1a

  MODULE PURE FUNCTION Int64_fnv_1a(key) RESULT(ans)
    INTEGER(INT64), INTENT(IN) :: key(:)
    !! key to hash, an array of 64 bit integers
    INTEGER(INT_HASH) :: ans
    !! hash value, a signed 32 bit integer
  END FUNCTION Int64_fnv_1a

  MODULE PURE FUNCTION Char_fnv_1a(key) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: key
    !! key to hash, a character string
    INTEGER(INT_HASH) :: ans
    !! hash value, a signed 32 bit integer
  END FUNCTION Char_fnv_1a
END INTERFACE fnv_1a_hash

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-25
! summary: NMHASH32 hash of an integer array or a character string
!
! Computes the 32 bit NMHASH32 hash of `key` for a given `seed`.
! The key is a rank 1 integer array or a character string.
! The same key and seed always give the same hash.
!
! The function reads integer and character keys as a sequence of bytes.
! The bytes follow the memory order of the machine.
! The algorithm depends on the number of bytes in the key.
! It uses one method for each of these ranges of key size in bytes.
! The ranges are 0 to 4, 5 to 8, 9 to 32, 33 to 255 and 256 or more.
!
! This is the scalar algorithm of James Z. M. Gao. It uses no vector
! instructions.
!
! @note
! The result is a signed integer.
! Use [[new_nmhash32_seed]] to get a random seed.
! @endnote
!
! Examples
!
! - [test 1](|base|Hashing/examples/nmhash32_test_1.F90)
!   exact values and all key types
! - [test 2](|base|Hashing/examples/nmhash32_test_2.F90)
!
! See also: [[nmhash32x]], [[new_nmhash32_seed]]

INTERFACE nmhash32
  MODULE PURE FUNCTION Int8_nmhash32(key, seed) RESULT(ans)
    INTEGER(INT8), INTENT(IN) :: key(0:)
    !! key to hash, an array of 8 bit integers
    INTEGER(INT32), INTENT(IN) :: seed
    !! seed of the hash
    INTEGER(INT_HASH) :: ans
    !! hash value, a signed 32 bit integer
  END FUNCTION Int8_nmhash32

  MODULE PURE FUNCTION Int16_nmhash32(key, seed) RESULT(ans)
    INTEGER(INT16), INTENT(IN) :: key(0:)
    !! key to hash, an array of 16 bit integers
    INTEGER(INT32), INTENT(IN) :: seed
    !! seed of the hash
    INTEGER(INT_HASH) :: ans
    !! hash value, a signed 32 bit integer
  END FUNCTION Int16_nmhash32

  MODULE PURE FUNCTION Int32_nmhash32(key, seed) RESULT(ans)
    INTEGER(INT32), INTENT(IN) :: key(0:)
    !! key to hash, an array of 32 bit integers
    INTEGER(INT32), INTENT(IN) :: seed
    !! seed of the hash
    INTEGER(INT_HASH) :: ans
    !! hash value, a signed 32 bit integer
  END FUNCTION Int32_nmhash32

  MODULE PURE FUNCTION Int64_nmhash32(key, seed) RESULT(ans)
    INTEGER(INT64), INTENT(IN) :: key(0:)
    !! key to hash, an array of 64 bit integers
    INTEGER(INT32), INTENT(IN) :: seed
    !! seed of the hash
    INTEGER(INT_HASH) :: ans
    !! hash value, a signed 32 bit integer
  END FUNCTION Int64_nmhash32

  MODULE PURE FUNCTION Char_nmhash32(key, seed) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: key
    !! key to hash, a character string
    INTEGER(INT32), INTENT(IN) :: seed
    !! seed of the hash
    INTEGER(INT_HASH) :: ans
    !! hash value, a signed 32 bit integer
  END FUNCTION Char_nmhash32
END INTERFACE nmhash32

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-25
! summary: NMHASH32X hash of an integer array or a character string
!
! Computes the 32 bit NMHASH32X hash of `key` for a given `seed`.
! The key is a rank 1 integer array or a character string.
! The same key and seed always give the same hash.
!
! The function reads integer and character keys as a sequence of bytes.
! The bytes follow the memory order of the machine.
! The algorithm depends on the number of bytes in the key.
! It uses one method for each of these ranges of key size in bytes.
! The ranges are 0 to 4, 5 to 8, 9 to 255 and 256 or more.
!
! This is the scalar algorithm of James Z. M. Gao. It uses no vector
! instructions. NMHASH32X mixes the bits differently from [[nmhash32]].
!
! @note
! The result is a signed integer.
! Use [[new_nmhash32x_seed]] to get a random seed.
! @endnote
!
! Examples
!
! - [test 1](|base|Hashing/examples/nmhash32x_test_1.F90)
!   exact values and all key types
! - [test 2](|base|Hashing/examples/nmhash32x_test_2.F90)
!
! See also: [[nmhash32]], [[new_nmhash32x_seed]]

INTERFACE nmhash32x
  MODULE PURE FUNCTION Int8_nmhash32x(key, seed) RESULT(ans)
    INTEGER(INT8), INTENT(IN) :: key(0:)
    !! key to hash, an array of 8 bit integers
    INTEGER(INT32), INTENT(IN) :: seed
    !! seed of the hash
    INTEGER(INT_HASH) :: ans
    !! hash value, a signed 32 bit integer
  END FUNCTION Int8_nmhash32x

  MODULE PURE FUNCTION Int16_nmhash32x(key, seed) RESULT(ans)
    INTEGER(INT16), INTENT(IN) :: key(0:)
    !! key to hash, an array of 16 bit integers
    INTEGER(INT32), INTENT(IN) :: seed
    !! seed of the hash
    INTEGER(INT_HASH) :: ans
    !! hash value, a signed 32 bit integer
  END FUNCTION Int16_nmhash32x

  MODULE PURE FUNCTION Int32_nmhash32x(key, seed) RESULT(ans)
    INTEGER(INT32), INTENT(IN) :: key(0:)
    !! key to hash, an array of 32 bit integers
    INTEGER(INT32), INTENT(IN) :: seed
    !! seed of the hash
    INTEGER(INT_HASH) :: ans
    !! hash value, a signed 32 bit integer
  END FUNCTION Int32_nmhash32x

  MODULE PURE FUNCTION Int64_nmhash32x(key, seed) RESULT(ans)
    INTEGER(INT64), INTENT(IN) :: key(0:)
    !! key to hash, an array of 64 bit integers
    INTEGER(INT32), INTENT(IN) :: seed
    !! seed of the hash
    INTEGER(INT_HASH) :: ans
    !! hash value, a signed 32 bit integer
  END FUNCTION Int64_nmhash32x

  MODULE PURE FUNCTION Char_nmhash32x(key, seed) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: key
    !! key to hash, a character string
    INTEGER(INT32), INTENT(IN) :: seed
    !! seed of the hash
    INTEGER(INT_HASH) :: ans
    !! hash value, a signed 32 bit integer
  END FUNCTION Char_nmhash32x
END INTERFACE nmhash32x

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-25
! summary: WATER_HASH hash of an integer array or a character string
!
! Computes the 32 bit `water_hash` of `key` for a given `seed`.
! The key is a rank 1 integer array or a character string.
! The same key and seed always give the same hash.
!
! The function reads integer and character keys as a sequence of bytes.
! The bytes follow the memory order of the machine.
! The seed is a 64 bit integer, unlike the 32 bit seed of [[nmhash32]].
!
! This is a Fortran version of the `waterhash` algorithm of Tommy
! Ettinger. It is a variant of `wyhash` with 32 bit output.
!
! @note
! The result is a signed integer.
! Use [[new_water_hash_seed]] to get a random seed.
! @endnote
!
! @warning
! This is not a cryptographic hash.
! @endwarning
!
! Examples
!
! - [test 1](|base|Hashing/examples/water_hash_test_1.F90)
!   exact values and all key types
!
! See also: [[nmhash32]], [[new_water_hash_seed]]

INTERFACE water_hash
  MODULE PURE FUNCTION Int8_water_hash(key, seed) RESULT(ans)
    INTEGER(INT8), INTENT(IN) :: key(0:)
    !! key to hash, an array of 8 bit integers
    INTEGER(INT64), INTENT(IN) :: seed
    !! seed of the hash, a 64 bit integer
    INTEGER(INT_HASH) :: ans
    !! hash value, a signed 32 bit integer
  END FUNCTION Int8_water_hash

  MODULE PURE FUNCTION Int16_water_hash(key, seed) RESULT(ans)
    INTEGER(INT16), INTENT(IN) :: key(0:)
    !! key to hash, an array of 16 bit integers
    INTEGER(INT64), INTENT(IN) :: seed
    !! seed of the hash, a 64 bit integer
    INTEGER(INT_HASH) :: ans
    !! hash value, a signed 32 bit integer
  END FUNCTION Int16_water_hash

  MODULE PURE FUNCTION Int32_water_hash(key, seed) RESULT(ans)
    INTEGER(INT32), INTENT(IN) :: key(0:)
    !! key to hash, an array of 32 bit integers
    INTEGER(INT64), INTENT(IN) :: seed
    !! seed of the hash, a 64 bit integer
    INTEGER(INT_HASH) :: ans
    !! hash value, a signed 32 bit integer
  END FUNCTION Int32_water_hash

  MODULE PURE FUNCTION Int64_water_hash(key, seed) RESULT(ans)
    INTEGER(INT64), INTENT(IN) :: key(0:)
    !! key to hash, an array of 64 bit integers
    INTEGER(INT64), INTENT(IN) :: seed
    !! seed of the hash, a 64 bit integer
    INTEGER(INT_HASH) :: ans
    !! hash value, a signed 32 bit integer
  END FUNCTION Int64_water_hash

  MODULE PURE FUNCTION Char_water_hash(key, seed) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: key
    !! key to hash, a character string
    INTEGER(INT64), INTENT(IN) :: seed
    !! seed of the hash, a 64 bit integer
    INTEGER(INT_HASH) :: ans
    !! hash value, a signed 32 bit integer
  END FUNCTION Char_water_hash
END INTERFACE water_hash

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-25
! summary: Draws a new random seed for water_hash
!
! Replaces `seed` by a pseudo random 64 bit integer.
! The new value always differs from the old value of `seed`.
!
! The routine uses the intrinsic `RANDOM_NUMBER`.
! Call `RANDOM_SEED` first to control the sequence.
!
! Examples
!
! - [test 1](|base|Hashing/examples/new_water_hash_seed_test_1.F90)
!
! See also: [[water_hash]]

INTERFACE
  MODULE SUBROUTINE new_water_hash_seed(seed)
    INTEGER(INT64), INTENT(INOUT) :: seed
    !! current seed on input, must have a value; new seed on output
  END SUBROUTINE new_water_hash_seed
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-25
! summary: Draws a new random seed for nmhash32
!
! Replaces `seed` by a pseudo random 32 bit integer.
! The new value always differs from the old value of `seed`.
!
! The routine uses the intrinsic `RANDOM_NUMBER`.
! Call `RANDOM_SEED` first to control the sequence.
!
! Examples
!
! - [test 1](|base|Hashing/examples/new_nmhash32_seed_test_1.F90)
!
! See also: [[nmhash32]]

INTERFACE
  MODULE SUBROUTINE new_nmhash32_seed(seed)
    INTEGER(INT_HASH), INTENT(INOUT) :: seed
    !! current seed on input, must have a value; new seed on output
  END SUBROUTINE new_nmhash32_seed
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-25
! summary: Draws a new random seed for nmhash32x
!
! Replaces `seed` by a pseudo random 32 bit integer.
! The new value always differs from the old value of `seed`.
!
! The routine uses the intrinsic `RANDOM_NUMBER`.
! Call `RANDOM_SEED` first to control the sequence.
!
! Examples
!
! - [test 1](|base|Hashing/examples/new_nmhash32x_seed_test_1.F90)
!
! See also: [[nmhash32x]]

INTERFACE
  MODULE SUBROUTINE new_nmhash32x_seed(seed)
    INTEGER(INT_HASH), INTENT(INOUT) :: seed
    !! current seed on input, must have a value; new seed on output
  END SUBROUTINE new_nmhash32x_seed
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

CONTAINS

!> author: Vikas Sharma, Ph. D.
! date: 2023-07-25
! summary: Maps a 32 bit integer to a hash value with `nbits` bits
!
! Multiplies `key` by the Fibonacci multiplier, which is `2**32`
! divided by the golden ratio. It returns the top `nbits` bits of the
! product as a non-negative integer.
!
! The result lies in the range `0` to `2**nbits - 1`.
! If `nbits` is 0, the result is 0.
!
! @note
! `nbits` must be between 0 and 31. The function does not check this.
! @endnote
!
! This function is elemental. `key` and `nbits` can be arrays.
!
! Returns:
!   sample : INTEGER(INT32) - the hash value
!
! Examples
!
! - [test 1](|base|Hashing/examples/fibonacci_hash_test_1.F90)
! - [test 2](|base|Hashing/examples/fibonacci_hash_test_2.F90)
!   all values of `nbits`
!
! See also: [[universal_mult_hash]]

ELEMENTAL FUNCTION fibonacci_hash(key, nbits) RESULT(sample)
  INTEGER(INT32), INTENT(IN) :: key
  !! the integer to hash
  INTEGER, INTENT(IN) :: nbits
  !! number of bits of the hash value, between 0 and 31
  INTEGER(INT32) :: sample
  !! the hash value
  sample = ISHFT(key * pow32_over_phi, -32 + nbits)
END FUNCTION fibonacci_hash

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-25
! summary: Maps a 32 bit integer to a hash value with `nbits` bits,
!   using a random odd multiplier
!
! Multiplies `key` by `seed`. It returns the top `nbits` bits of the
! product as a non-negative integer.
!
! The result lies in the range `0` to `2**nbits - 1`.
! If `nbits` is 0, the result is 0.
!
! Get a suitable `seed` from [[odd_random_integer]].
! With the Fibonacci multiplier as `seed`, the result equals
! [[fibonacci_hash]].
!
! @note
! `seed` should be odd, and `nbits` must be between 0 and 31.
! The function does not check them.
! @endnote
!
! This function is elemental. All arguments can be arrays.
!
! Returns:
!   sample : INTEGER(INT32) - the hash value
!
! Examples
!
! - [test 1](|base|Hashing/examples/universal_mult_hash_test_1.F90)
!
! See also: [[fibonacci_hash]], [[odd_random_integer]]

ELEMENTAL FUNCTION universal_mult_hash(key, seed, nbits) RESULT(sample)
  INTEGER(INT32), INTENT(IN) :: key
  !! the integer to hash
  INTEGER(INT32), INTENT(IN) :: seed
  !! odd multiplier
  INTEGER, INTENT(IN) :: nbits
  !! number of bits of the hash value, between 0 and 31
  INTEGER(INT32) :: sample
  !! the hash value
  sample = ISHFT(key * seed, -32 + nbits)
END FUNCTION universal_mult_hash

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-25
! summary: Draws a random odd 32 bit integer
!
! Returns a pseudo random integer in `harvest`.
! All odd integers of kind `INT32` have the same probability.
! The value can be positive or negative.
!
! Use it as the `seed` of [[universal_mult_hash]].
!
! The routine uses the Fortran intrinsic `RANDOM_NUMBER`. Call
! `RANDOM_SEED` first to control the sequence.
!
! Examples
!
! - [test 1](|base|Hashing/examples/odd_random_integer_test_1.F90)
!
! See also: [[universal_mult_hash]]

SUBROUTINE odd_random_integer(harvest)
  INTEGER(INT32), INTENT(OUT) :: harvest
  !! a random odd integer
  REAL(dp) :: sample
  CALL RANDOM_NUMBER(sample)
  harvest = INT(FLOOR(sample * 2_INT64**32, INT64) - 2_INT64**31, &
    & INT32)
  harvest = ISHFT(harvest, 1) + 1_INT32
END SUBROUTINE odd_random_integer

END MODULE Hashing32
