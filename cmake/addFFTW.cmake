# This program is a part of EASIFEM library Expandable And Scalable
# Infrastructure for Finite Element Methods htttps://www.easifem.com Vikas
# Sharma, Ph.D., vickysharma0812@gmail.com
#
# This program is free software: you can redistribute it and/or modify it under
# the terms of the GNU General Public License as published by the Free Software
# Foundation, either version 3 of the License, or (at your option) any later
# version.
#
# This program is distributed in the hope that it will be useful, but WITHOUT
# ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
# FOR A PARTICULAR PURPOSE.  See the GNU General Public License for more
# details.
#
# You should have received a copy of the GNU General Public License along with
# this program.  If not, see <https: //www.gnu.org/licenses/>
#

option(USE_FFTW "Use the FFTW library" OFF)
if(USE_FFTW)

  list(APPEND TARGET_COMPILE_DEF "-DUSE_FFTW")

  find_library(FFTW_LIBRARIES NAMES fftw fftw3 REQUIRED)

  target_link_libraries(${PROJECT_NAME} PUBLIC ${FFTW_LIBRARIES})
  message(STATUS "FFTW_LIBRARY : ${FFTW_LIBRARIES}")

  # The single-precision library (fftwf_* routines) is optional. Look for it
  # next to the double-precision library first. FFTW3.F90 declares the
  # fftwf_* routines only when it is found (USE_FFTW_FLOAT).
  get_filename_component(FFTW_LIBRARY_DIR ${FFTW_LIBRARIES} DIRECTORY)
  find_library(FFTWF_LIBRARY NAMES fftw3f HINTS ${FFTW_LIBRARY_DIR})

  if(FFTWF_LIBRARY)
    list(APPEND TARGET_COMPILE_DEF "-DUSE_FFTW_FLOAT")
    target_link_libraries(${PROJECT_NAME} PUBLIC ${FFTWF_LIBRARY})
    message(STATUS "FFTWF_LIBRARY : ${FFTWF_LIBRARY}")
  else()
    message(STATUS "FFTWF_LIBRARY : not found, no fftwf_* routines")
  endif()

else()

  message(STATUS "NOT USING FFTW LIBRARIES")

endif()
