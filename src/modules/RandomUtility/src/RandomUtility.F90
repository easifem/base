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
! date: 2026-02-26
! summary: Random numbers, random selection and seeded generators.
!
! This module has two groups of random number routines.
!
! 1. `RandomValue` uses the intrinsic `RANDOM_NUMBER`.
!    It is not `PURE`, and the result changes from call to call.
!    Call the intrinsic `RANDOM_SEED` to control the sequence.
!    It returns a uniform or a normal real number.
!    It also returns a real or an integer between two bounds.
!    It can also pick a random entry of a vector or a matrix.
! 2. `UniformRandomValue`, `UniformRandomValueScalar`,
!    `UniformUnitRandomValue` and `NormalRandomValue` are `PURE`.
!    They use the Park-Miller "minimal standard" generator.
!    They take an integer `seed` and never update it.
!    The same `seed` always gives the same result.
!
! The default `seed` is 1.
! `seed` can be any integer, including zero and negative values.
! The generator maps it into `1..2147483646`.
! Hence `seed = 0` gives the same result as `seed = 1`.
! The generator then runs 10 steps and drops their values.
! Without these steps, a small `seed` gives a first value close to zero.

MODULE RandomUtility
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
IMPLICIT NONE

PRIVATE
PUBLIC :: RandomValue
PUBLIC :: UniformRandomValue
PUBLIC :: UniformRandomValueScalar
PUBLIC :: NormalRandomValue
PUBLIC :: UniformUnitRandomValue

!----------------------------------------------------------------------------
!                                                                RandomValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-26
! summary: Returns a random real number from a distribution.
!
! Returns a random real number.
! The result changes from call to call.
!
! - If `distribution` is absent or `"Uniform"`, the result is uniform in
!   `[0, 1)`.
! - If `distribution` is `"Normal"`, the result is a sample of the
!   standard normal distribution. The mean is 0 and the variance is 1.
! - If `distribution` is `"Binomial"`, the result is the sum of 20
!   uniform numbers minus 10.
!   It lies in `[-10, 10)` and has mean 0 and variance `20/12`.
! - For any other name, the routine prints an error with `ErrorMsg`.
!   The result is then uniform in `[0, 1)`.
!
! The routine ignores the case of the name.
!
! @note
! `"Binomial"` does not give a binomial distribution. It exists for old
! code only. Use `"Normal"` instead.
! @endnote
!
! Changes:
!   - 2026-12-12: Added `"Normal"`. The routine ignores the case of the
!     name and prints an error for an unknown name.
!
! Returns:
!   ans : REAL(DFP) - random number
!
! Formula:
!   $$\mathrm{ans} = u, \quad u \in [0, 1)
!     \quad \text{(Uniform)}$$
!   $$\mathrm{ans} = \sqrt{-2 \ln (1 - u_1)}\, \cos(2 \pi u_2)
!     \quad \text{(Normal)}$$
!   $$\mathrm{ans} = \sum_{i=1}^{20} u_i - 10
!     \quad \text{(Binomial)}$$
!
! Examples
!
! - [test 1](|base|RandomUtility/examples/RandomValue_test_1.F90)
! - [test 13](|base|RandomUtility/examples/RandomValue_test_13.F90)
!   with `"Normal"`, and names in upper and lower case
!
! See also: [[RandomValue]]

INTERFACE RandomValue
  MODULE FUNCTION obj_RandomValue1(distribution) RESULT(ans)
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: distribution
    !! name of the distribution: `"Uniform"` (default), `"Normal"` or
    !! `"Binomial"`, in upper or lower case
    REAL(DFP) :: ans
    !! random number
  END FUNCTION obj_RandomValue1
END INTERFACE RandomValue

!----------------------------------------------------------------------------
!                                                                RandomValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-26
! summary: Returns a uniform random real number between from and to.
!
! Returns a random real number between `from` and `to`.
! The values are uniformly distributed.
! The result changes from call to call.
!
! - The order of `from` and `to` does not matter.
! - The result is in `[MIN(from, to), MAX(from, to))`.
!   Rounding can make it reach the upper bound.
! - If `from = to`, the result is `from`.
!
! Returns:
!   ans : REAL(DFP) - random number between `from` and `to`
!
! Formula:
!   $$\mathrm{ans} = \min(\mathrm{from}, \mathrm{to})
!     + |\mathrm{to} - \mathrm{from}|\, u, \quad u \in [0, 1)$$
!
! Examples
!
! - [test 2](|base|RandomUtility/examples/RandomValue_test_2.F90)
!
! See also: [[RandomValue]]

INTERFACE RandomValue
  MODULE FUNCTION obj_RandomValue2(from, to) RESULT(ans)
    REAL(DFP), INTENT(IN) :: from, to
    !! one end of the interval, and the other end of the interval
    REAL(DFP) :: ans
    !! random number between `from` and `to`
  END FUNCTION obj_RandomValue2
END INTERFACE RandomValue

!----------------------------------------------------------------------------
!                                                                RandomValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-26
! summary: Returns a random integer between from and to.
!
! Returns a random integer between `from` and `to`, both included.
! The result changes from call to call.
!
! - All integers in the range are equally likely, including both
!   end points.
! - The order of `from` and `to` does not matter.
! - If `from = to`, the result is `from`.
!
! Changes:
!   - 2026-12-12: The result is correct for ranges wider than
!     `HUGE(1_INT32)`.
!
! Returns:
!   ans : INTEGER(I4B) - random integer between `from` and `to`
!
! Formula:
!   $$\mathrm{ans} = l + \left\lfloor (h - l + 1)\, u \right\rfloor,
!     \quad l = \min(\mathrm{from}, \mathrm{to}),\;
!     h = \max(\mathrm{from}, \mathrm{to}),\; u \in [0, 1)$$
!
! Examples
!
! - [test 3](|base|RandomUtility/examples/RandomValue_test_3.F90)
! - [test 8](|base|RandomUtility/examples/RandomValue_test_8.F90)
!   with equal probability of all integers
! - [test 11](|base|RandomUtility/examples/RandomValue_test_11.F90)
!   with a range wider than `HUGE(1_I4B)`
! - [test 12](|base|RandomUtility/examples/RandomValue_test_12.F90)
!   with the full `INT32` range
!
! See also: [[RandomValue]]

INTERFACE RandomValue
  MODULE FUNCTION obj_RandomValue3(from, to) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: from, to
    !! one end of the range, and the other end of the range
    INTEGER(I4B) :: ans
    !! random integer between `from` and `to`
  END FUNCTION obj_RandomValue3
END INTERFACE RandomValue

!----------------------------------------------------------------------------
!                                                                RandomValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-26
! summary: Returns a randomly selected entry of an integer vector.
!
! Returns one entry of an integer vector, chosen at random.
! Every entry is equally likely.
!
! If `val` is empty, the result is zero.
! The result changes from call to call.
!
! Returns:
!   ans : INTEGER(I4B) - an entry of `val`
!
! Examples
!
! - [test 4](|base|RandomUtility/examples/RandomValue_test_4.F90)
! - [test 8](|base|RandomUtility/examples/RandomValue_test_8.F90)
!   with equal probability of all entries
! - [test 9](|base|RandomUtility/examples/RandomValue_test_9.F90)
!   with an empty vector
!
! See also: [[RandomValue]]

INTERFACE RandomValue
  MODULE FUNCTION obj_RandomValue4(val) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: val(:)
    !! vector of values
    INTEGER(I4B) :: ans
    !! randomly selected entry of `val`
  END FUNCTION obj_RandomValue4
END INTERFACE RandomValue

!----------------------------------------------------------------------------
!                                                                 RandomValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-26
! summary: Returns a randomly selected entry of an integer matrix.
!
! Returns one entry of an integer matrix, chosen at random.
! It picks the row and the column independently and uniformly.
! Every entry is equally likely.
!
! If `val` is empty, the result is zero.
! The result changes from call to call.
!
! Returns:
!   ans : INTEGER(I4B) - an entry of `val`
!
! Examples
!
! - [test 5](|base|RandomUtility/examples/RandomValue_test_5.F90)
! - [test 9](|base|RandomUtility/examples/RandomValue_test_9.F90)
!   with an empty matrix
! - [test 10](|base|RandomUtility/examples/RandomValue_test_10.F90)
!   with equal probability of all entries
!
! See also: [[RandomValue]]

INTERFACE RandomValue
  MODULE FUNCTION obj_RandomValue5(val) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: val(:, :)
    !! matrix of values
    INTEGER(I4B) :: ans
    !! randomly selected entry of `val`
  END FUNCTION obj_RandomValue5
END INTERFACE RandomValue

!----------------------------------------------------------------------------
!                                                                RandomValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-26
! summary: Returns a randomly selected entry of a real vector.
!
! Returns one entry of a real vector, chosen at random.
! Every entry is equally likely.
!
! If `val` is empty, the result is zero.
! The result changes from call to call.
!
! Returns:
!   ans : REAL(DFP) - an entry of `val`
!
! Examples
!
! - [test 6](|base|RandomUtility/examples/RandomValue_test_6.F90)
! - [test 9](|base|RandomUtility/examples/RandomValue_test_9.F90)
!   with an empty vector
!
! See also: [[RandomValue]]

INTERFACE RandomValue
  MODULE FUNCTION obj_RandomValue6(val) RESULT(ans)
    REAL(DFP), INTENT(IN) :: val(:)
    !! vector of values
    REAL(DFP) :: ans
    !! randomly selected entry of `val`
  END FUNCTION obj_RandomValue6
END INTERFACE RandomValue

!----------------------------------------------------------------------------
!                                                                 RandomValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-26
! summary: Returns a randomly selected entry of a real matrix.
!
! Returns one entry of a real matrix, chosen at random.
! It picks the row and the column independently and uniformly.
! Every entry is equally likely.
!
! If `val` is empty, the result is zero.
! The result changes from call to call.
!
! Returns:
!   ans : REAL(DFP) - an entry of `val`
!
! Examples
!
! - [test 7](|base|RandomUtility/examples/RandomValue_test_7.F90)
! - [test 9](|base|RandomUtility/examples/RandomValue_test_9.F90)
!   with an empty matrix
! - [test 10](|base|RandomUtility/examples/RandomValue_test_10.F90)
!   with equal probability of all entries
!
! See also: [[RandomValue]]

INTERFACE RandomValue
  MODULE FUNCTION obj_RandomValue7(val) RESULT(ans)
    REAL(DFP), INTENT(IN) :: val(:, :)
    !! matrix of values
    REAL(DFP) :: ans
    !! randomly selected entry of `val`
  END FUNCTION obj_RandomValue7
END INTERFACE RandomValue

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-26
! summary: Returns a vector of seeded uniform random numbers in (0, 1).
!
! Returns `n` pseudorandom numbers in `(0, 1)`.
! The numbers come from the Park-Miller "minimal standard" generator.
! The code follows `rvec_uniform_01` of John Burkardt.
!
! The same `seed` always gives the same vector.
! The routine never updates `seed`.
! The default `seed` is 1.
! `seed` can be any integer.
! The routine maps it into `1..2147483646`.
! Hence `seed = 0` gives the same result as `seed = 1`.
!
! The first values do not depend on `n`.
! If `n <= 0`, the result is an empty vector.
!
! The routine drops the first 10 values of the generator.
! Hence the result differs from that of `rvec_uniform_01`.
!
! The division by $2^{31} - 1$ is done in `REAL64`.
! With `REAL32` the values stay below 1.
!
! Changes:
!   - 2026-12-12: The routine drops the first 10 values of the
!     generator. All values for a given `seed` have changed.
!   - 2026-12-12: The routine divides by $2^{31} - 1$ exactly.
!     Before, it used the truncated factor `4.656612875E-10`.
!
! Returns:
!   ans : REAL(DFP), rank(1) - pseudorandom values, `SIZE(ans) = n`
!
! Formula:
!   $$s_0 = \mathrm{seed}, \quad
!     s_i = 16807\, s_{i-1} \bmod (2^{31} - 1), \quad
!     \mathrm{ans}_i = \frac{s_{i+10}}{2^{31} - 1}$$
!   where `seed` is first mapped into `1..2147483646`.
!
! Examples
!
! - [test 1](|base|RandomUtility/examples/UniformRandomValue_test_1.F90)
!   seed, default seed, range
! - [test 3](|base|RandomUtility/examples/UniformRandomValue_test_3.F90)
!   edge cases of `n` and `seed`
!
! See also: [[UniformRandomValue2]], [[UniformRandomValueScalar1]]

INTERFACE UniformRandomValue
  MODULE PURE FUNCTION UniformRandomValue1(n, seed) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of values to return
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: seed
    !! seed of the generator, default 1. It is not updated.
    REAL(DFP) :: ans(n)
    !! pseudorandom values in `(0, 1)`
  END FUNCTION UniformRandomValue1
END INTERFACE UniformRandomValue

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-26
! summary: Returns a vector of seeded uniform random numbers in (a, b).
!
! Returns `n` pseudorandom numbers between `a` and `b`.
! It scales the values of `UniformRandomValue(n, seed)` to this interval.
!
! The same `seed` always gives the same vector.
! The routine never updates `seed`.
! The default `seed` is 1, and `seed = 0` gives the same result as 1.
!
! If `a > b`, the values are in `(b, a)`.
! If `a = b`, every value is `a`.
! If `n <= 0`, the result is an empty vector.
!
! Changes:
!   - 2026-12-12: The routine drops the first 10 values of the
!     generator. All values for a given `seed` have changed.
!
! Returns:
!   ans : REAL(DFP), rank(1) - pseudorandom values, `SIZE(ans) = n`
!
! Formula:
!   $$\mathrm{ans}_i = a + (b - a)\, u_i$$
!   where $u_i$ are the values of `UniformRandomValue(n, seed)`.
!
! Examples
!
! - [test 2](|base|RandomUtility/examples/UniformRandomValue_test_2.F90)
!   range, scaling, `a > b`
! - [test 3](|base|RandomUtility/examples/UniformRandomValue_test_3.F90)
!   edge cases of `n`, `seed`, `a` and `b`
!
! See also: [[UniformRandomValue1]]

INTERFACE UniformRandomValue
  MODULE PURE FUNCTION UniformRandomValue2(n, a, b, seed) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of values to return
    REAL(DFP), INTENT(IN) :: a
    !! one end of the interval
    REAL(DFP), INTENT(IN) :: b
    !! other end of the interval
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: seed
    !! seed of the generator, default 1. It is not updated.
    REAL(DFP) :: ans(n)
    !! pseudorandom values between `a` and `b`
  END FUNCTION UniformRandomValue2
END INTERFACE UniformRandomValue

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-26
! summary: Returns one seeded uniform random number in (0, 1).
!
! Returns one pseudorandom number in `(0, 1)`.
! The number comes from the Park-Miller "minimal standard" generator.
! It equals the first entry of `UniformRandomValue(1, seed)`.
!
! Calls with the same `seed` return the same value.
! The routine never updates `seed`.
! The default `seed` is 1, and `seed = 0` gives the same result as 1.
!
! The routine drops the first 10 values of the generator.
! Hence consecutive seeds give very different values.
!
! Changes:
!   - 2026-12-12: The routine drops the first 10 values of the
!     generator. The value for a given `seed` has changed.
!   - 2026-12-12: The routine divides by $2^{31} - 1$ exactly.
!     Before, it used the truncated factor `4.656612875E-10`.
!
! Returns:
!   ans : REAL(DFP) - pseudorandom value in `(0, 1)`
!
! Formula:
!   $$\mathrm{ans} = \frac{16807^{11}\, \mathrm{seed} \bmod (2^{31} - 1)}
!     {2^{31} - 1}$$
!   where `seed` is first mapped into `1..2147483646`.
!
! Examples
!
! - [test 1](|base|RandomUtility/examples/UniformRandomValueScalar_test_1.F90)
! - [test 2](|base|RandomUtility/examples/UniformRandomValueScalar_test_2.F90)
!   small and consecutive seeds
! - [test 3](|base|RandomUtility/examples/UniformRandomValueScalar_test_3.F90)
!   exact division by $2^{31} - 1$
!
! See also: [[UniformRandomValue1]]

INTERFACE UniformRandomValueScalar
  MODULE PURE FUNCTION UniformRandomValueScalar1(seed) RESULT(ans)
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: seed
    !! seed of the generator, default 1. It is not updated.
    REAL(DFP) :: ans
    !! pseudorandom value in `(0, 1)`
  END FUNCTION UniformRandomValueScalar1
END INTERFACE UniformRandomValueScalar

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-26
! summary: Returns a seeded random unit vector.
!
! Returns a vector of length 1 with a random direction.
! The direction is uniformly distributed on the unit sphere.
!
! The routine takes `m` values of `NormalRandomValue(m, seed)`.
! It divides them by their Euclidean norm.
!
! The same `seed` always gives the same vector.
! The default `seed` is 1, and `seed = 0` gives the same result as 1.
! For `m = 1`, the result is `1` or `-1`.
! If `m <= 0`, the result is an empty vector.
!
! Changes:
!   - 2026-12-12: The vector for a given `seed` has changed, because
!     `NormalRandomValue` has changed. Small seeds no longer give a
!     vector with two large first entries.
!
! Returns:
!   w : REAL(DFP), rank(1) - unit vector, `SIZE(w) = m`
!
! Formula:
!   $$w = \frac{z}{\|z\|_2}, \quad z = \mathrm{NormalRandomValue}(m,
!     \mathrm{seed})$$
!
! Examples
!
! - [test 1](|base|RandomUtility/examples/UniformUnitRandomValue_test_1.F90)
! - [test 2](|base|RandomUtility/examples/UniformUnitRandomValue_test_2.F90)
!   `m = 0`, `m = 1` and the default seed
! - [test 3](|base|RandomUtility/examples/UniformUnitRandomValue_test_3.F90)
!   uniform direction over small seeds
!
! See also: [[NormalRandomValue1]]

INTERFACE UniformUnitRandomValue
  MODULE PURE FUNCTION UniformUnitRandomValue1(m, seed) RESULT(w)
    INTEGER(I4B), INTENT(IN) :: m
    !! size of the vector
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: seed
    !! seed of the generator, default 1. It is not updated.
    REAL(DFP) :: w(m)
    !! unit vector, `SIZE(w) = m`
  END FUNCTION UniformUnitRandomValue1
END INTERFACE UniformUnitRandomValue

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-26
! summary: Returns seeded samples of the standard normal distribution.
!
! Returns `n` samples of the standard normal distribution.
! The distribution has mean 0 and standard deviation 1.
! The routine uses the Box-Muller method on pairs of uniform values.
! The uniform values come from `UniformRandomValue`.
! The code follows `rvec_normal_01` of John Burkardt.
!
! The same `seed` always gives the same vector.
! The routine never updates `seed`.
! The default `seed` is 1, and `seed = 0` gives the same result as 1.
!
! Each pair of uniform values gives two normal values.
! If `n` is odd, the routine drops the second value of the last pair.
! For `n = 1`, the result is the first value of the result for `n = 2`.
! If `n <= 0`, the result is an empty vector.
!
! Changes:
!   - 2026-12-12: The values for a given `seed` have changed, because
!     `UniformRandomValue` has changed. Small seeds no longer give an
!     extreme first pair.
!
! Returns:
!   x :REAL(DFP), rank(1) - normal samples, `SIZE(x) = MAX(n, 0)`
!
! Formula:
!   $$x_{2p-1} = \sqrt{-2 \ln u_{2p-1}}\, \cos(2 \pi u_{2p}), \quad
!     x_{2p} = \sqrt{-2 \ln u_{2p-1}}\, \sin(2 \pi u_{2p})$$
!   where $u_i$ are the values of `UniformRandomValue(., seed)`.
!
! Examples
!
! - [test 1](|base|RandomUtility/examples/NormalRandomValue_test_1.F90)
!   odd `n`, mean and standard deviation
! - [test 2](|base|RandomUtility/examples/NormalRandomValue_test_2.F90)
!   even `n`
! - [test 3](|base|RandomUtility/examples/NormalRandomValue_test_3.F90)
!   `n = 1` and `seed = 0`
! - [test 4](|base|RandomUtility/examples/NormalRandomValue_test_4.F90)
!   first pair for small seeds
!
! See also: [[UniformRandomValue1]], [[UniformUnitRandomValue1]]

INTERFACE NormalRandomValue
  MODULE PURE FUNCTION NormalRandomValue1(n, seed) RESULT(x)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of samples
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: seed
    !! seed of the generator, default 1. It is not updated.
    REAL(DFP) :: x(n)
    !! normal samples, empty if `n <= 0`
  END FUNCTION NormalRandomValue1
END INTERFACE NormalRandomValue

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE RandomUtility
