# This file is a part of easifem-base
# (c) 2021, Vikas Sharma, Ph.D.
# All right reserved
#
# log
# 1/03/2021 this file was created
#-----------------------------------------------------------------------

SET(src_path "${CMAKE_CURRENT_LIST_DIR}/src/")
TARGET_SOURCES(
  ${PROJECT_NAME} PRIVATE
  ${src_path}/STConvectiveMatrix_Method@Methods.F90
  ${src_path}/STConvectiveMatrix_Method@STCM_1.F90
  ${src_path}/STConvectiveMatrix_Method@STCM_2.F90
  ${src_path}/STConvectiveMatrix_Method@STCM_3.F90
  ${src_path}/STConvectiveMatrix_Method@STCM_4.F90
  ${src_path}/STConvectiveMatrix_Method@STCM_5.F90
  ${src_path}/STConvectiveMatrix_Method@STCM_6.F90
  ${src_path}/STConvectiveMatrix_Method@STCM_7.F90
  ${src_path}/STConvectiveMatrix_Method@STCM_8.F90
  ${src_path}/STConvectiveMatrix_Method@STCM_9.F90
  ${src_path}/STConvectiveMatrix_Method@STCM_10.F90
  ${src_path}/STConvectiveMatrix_Method@STCM_11.F90
  ${src_path}/STConvectiveMatrix_Method@STCM_12.F90
  ${src_path}/STConvectiveMatrix_Method@STCM_13.F90
  ${src_path}/STConvectiveMatrix_Method@STCM_14.F90
  ${src_path}/STConvectiveMatrix_Method@STCM_15.F90
  ${src_path}/STConvectiveMatrix_Method@STCM_16.F90
  ${src_path}/STConvectiveMatrix_Method@STCM_17.F90
  )
