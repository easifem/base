# Fast Fourier transforms

The module `FFT_Method` computes discrete Fourier, cosine and sine transforms
of arrays. The caller passes an array and gets the transform back. The
[FFTW](https://www.fftw.org) library does the work.

```fortran
USE FFT_Method, ONLY: FFT, IFFT

COMPLEX(DFPC) :: x(64), y(64)

y = FFT(x)   ! forward transform
x = IFFT(y)  ! back to x
```

The module `FFTW3` in `src/modules/FFTW` holds the raw C bindings of FFTW.
Most code needs only `FFT_Method`.

## FFTW in brief

FFTW is a C library for fast Fourier transforms. Four ideas explain how
`FFT_Method` uses it.

**Plans.** FFTW first makes a *plan* for one transform of one size. The plan
picks the fastest algorithm. Then it *executes* the plan on the data. Making a
plan costs much more than running it. The simple routines such as `FFT` make
and destroy a plan at each call. A loop should use an `FFTPlan_`, which keeps
the plan.

**No scaling.** FFTW never scales its output. A forward and then a backward
transform multiply the data by the number of points `N`. `FFT_Method` scales
the result, so `IFFT(FFT(x))` returns `x`. The optional argument `scale`
selects the convention:

| `scale` | Forward transform | Inverse transform |
|---|---|---|
| `TypeFFTOpt%backward` (default) | 1 | 1/N |
| `TypeFFTOpt%ortho` | 1/sqrt(N) | 1/sqrt(N) |
| `TypeFFTOpt%forward` | 1/N | 1 |

The names are those of the `norm` argument of NumPy.

**Array order.** FFTW expects arrays in C order, with the last index running
fastest. Fortran stores the first index fastest. `FFT_Method` reverses the
dimensions for FFTW, so the caller never sees this.

**Real data.** The transform of real data is symmetric: the entry of the
frequency `-k` is the complex conjugate of the entry of `k`. So `RFFT` returns
only the frequencies `0` to `n/2`, which is `n/2 + 1` entries. For an array of
rank 2 or 3, `RFFT` halves the first dimension and keeps the others.

## Order of the frequencies

`FFT` returns the frequencies in the order of FFTW:

```text
0, 1, 2, ..., n/2 - 1, -n/2, ..., -2, -1     (even n)
0, 1, 2, ..., (n-1)/2, -(n-1)/2, ..., -1     (odd n)
```

`FFTFreq(n, d)` returns these frequencies, divided by `n * d`. For samples `d`
seconds apart, the frequencies are in Hz. `FFTShift` moves the frequency zero
to the center, which helps plots. `IFFTShift` undoes it.

## Routines

| Routine | What it does |
|---|---|
| `FFT`, `IFFT` | Complex to complex, rank 1 to 3 |
| `RFFT`, `IRFFT` | Real data to half spectrum and back, rank 1 to 3. `IRFFT` needs the length `n` of the real data |
| `DCT`, `IDCT` | Discrete cosine transform of type 1 to 4, real vectors |
| `DST`, `IDST` | Discrete sine transform of type 1 to 4, real vectors |
| `FFTFreq`, `RFFTFreq` | Frequency of each entry of `FFT` and `RFFT` |
| `FFTShift`, `IFFTShift` | Move the frequency zero to the center and back |
| `PowerSpectrum` | `ABS(RFFT(x))**2` |
| `Convolve` | Linear convolution of two real vectors |
| `Initiate`, `Execute`, `Execute_`, `DEALLOCATE`, `IsInitiated`, `Display` | Methods of the reusable plan `FFTPlan_` |

Each transform function has a subroutine twin whose name ends with `_`, such
as `FFT_(x, ans, tsize)`. The twin writes into `ans`, which the caller
allocates. `ans` may be larger than the result. The twin returns the extents
it wrote:

- `tsize` for a vector,
- `nrow` and `ncol` for a matrix,
- `dim1`, `dim2` and `dim3` for a rank 3 array.

`IRFFT_` also needs `n`, the length of the first dimension of the result, as
in `IRFFT_(x, n, ans, tsize)`.

The codes of the options are in `TypeFFTOpt` of `BaseType`:

| Codes | Used by |
|---|---|
| `backward`, `ortho`, `forward` | argument `scale` |
| `type1`, `type2`, `type3`, `type4` | arguments `dctType` and `dstType`, default `type2` |
| `fft`, `ifft`, `rfft`, `irfft` | argument `transform` of `Initiate` |
| `estimate`, `measure`, `patient` | argument `planner` of `Initiate`, default `estimate` |

The cosine and sine transforms follow the definitions of FFTW and are not
scaled. Their inverses undo them. The docs of `DCT` and `DST` give the
formulas.

## Reusable plans

```fortran
USE BaseType, ONLY: FFTPlan_, fftOpt => TypeFFTOpt
USE FFT_Method, ONLY: DEALLOCATE, Execute_, Initiate

TYPE(FFTPlan_) :: plan
INTEGER(I4B) :: nrow, ncol

CALL Initiate(plan, dims=[n1, n2], transform=fftOpt%rfft, &
              planner=fftOpt%measure)
DO step = 1, nstep
  CALL Execute_(plan, u, spec, nrow, ncol)
  ! ...
END DO
CALL DEALLOCATE(plan)
```

- `Execute_` writes into arrays of the caller, as `FFT_` does.
  `Execute` allocates `ans`, and reallocates it only if its shape differs.
- `planner=fftOpt%measure` or `%patient` makes FFTW time several plans
  and keep the fastest. This takes longer once, and pays off in a long loop.
- Do not copy a plan with `=`. Both copies would share one FFTW plan.
- A plan has one set of work arrays. Make one plan for each thread.

## Precision

FFTW computes in double precision. If `DFP` is single precision, the routines
copy the data to double precision and back. The
library does not need the single precision FFTW (`libfftw3f`).

## Build

Build `easifemBase` with `USE_FFTW=ON`. Without it, the routines exist, but
each one prints an error and stops.

If the link puts Intel MKL before FFTW, the FFTW calls go to the FFTW
interface of MKL. The results are the same. MKL rejects cosine and sine transforms of
one entry, so `FFT_Method` computes those itself. The tests pass with both
libraries.

## Tutorials

Start with tutorial 1. Each one is a small program that explains its steps and
shows the results.

| Tutorial | Topic |
|---|---|
| [1](examples/tutorials/FFT_tutorial_1.F90) | Find the frequencies and amplitudes in a sampled signal |
| [2](examples/tutorials/FFT_tutorial_2.F90) | Remove noise from a signal with a low-pass filter |
| [3](examples/tutorials/FFT_tutorial_3.F90) | Differentiate a periodic function with the FFT |
| [4](examples/tutorials/FFT_tutorial_4.F90) | Solve the periodic Poisson equation on a square |
| [5](examples/tutorials/FFT_tutorial_5.F90) | Chebyshev coefficients of a function with the DCT of type I |
| [6](examples/tutorials/FFT_tutorial_6.F90) | Solve the 2D heat equation with reusable plans |

```bash
cd src/modules/FFT/examples/tutorials
easifem run FFT_tutorial_1.F90
```

## Tests

The tests in `examples` compare the results with plain sums of O(n²)
operations. They also use the formulas of the cosine and sine transforms, and
round trips.

```bash
easifem install base --no-download
cd src/modules/FFT/examples
easifem run FFT_test_1.F90
```

| Test | Routines |
|---|---|
| `FFT_test_1`, `FFT_test_2` | `FFT`, `FFT_` of rank 1, 2 and 3 |
| `IFFT_test_1` | `IFFT`, `IFFT_` and the three scalings |
| `RFFT_test_1`, `IRFFT_test_1` | `RFFT`, `RFFT_`, `IRFFT`, `IRFFT_` |
| `DCT_test_1`, `DST_test_1` | `DCT`, `IDCT`, `DST`, `IDST` and their twins |
| `FFTFreq_test_1`, `FFTShift_test_1` | frequencies and shifts |
| `PowerSpectrum_test_1`, `Convolve_test_1` | `PowerSpectrum`, `Convolve` |
| `FFTPlan_test_1` | `FFTPlan_` and its methods |
