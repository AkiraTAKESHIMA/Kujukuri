module lib_io_json
  implicit none
  private
  !-------------------------------------------------------------
  ! Public procedures
  !-------------------------------------------------------------
  public :: jsonComma
  public :: jsonBool
  !-------------------------------------------------------------
contains
!===============================================================
!
!===============================================================
function jsonComma(i, imax) result(res)
  implicit none
  integer, intent(in) :: i, imax
  character(:), allocatable :: res

  allocate(character(1) :: res)
  if( i == imax )then
    res = ''
  else
    res = ','
  endif
end function jsonComma
!===============================================================
!
!===============================================================
function jsonBool(l) result(res)
  implicit none
  logical, intent(in) :: l
  character(:), allocatable :: res

  allocate(character(1) :: res)
  if( l )then
    res = 'true'
  else
    res = 'false'
  endif
end function jsonBool
!===============================================================
!
!===============================================================
end module lib_io_json
