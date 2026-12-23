! module written in fortan 2008

module kinds
  use, intrinsic:: iso_fortran_env
  ! integer:
  integer, parameter:: i8   = int8       ! 1  bytes, range = e+2
  integer, parameter:: i16  = int16      ! 2  bytes, range = e+4
  integer, parameter:: i32  = int32      ! 4  bytes, range = e+9
  integer, parameter:: i64  = int64      ! 8  bytes, range = e+18
  ! real:
  integer, parameter:: r32  = real32     ! 4  bytes, range = e+37,   precision = 6
  integer, parameter:: r64  = real64     ! 8  bytes, range = e+307,  precision = 15
  integer, parameter:: r128 = real128    ! 16 bytes, range = e+4931, precision = 33
end module kinds
