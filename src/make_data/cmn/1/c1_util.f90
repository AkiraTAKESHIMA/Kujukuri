module c1_util
  use lib_const
  use lib_base
  use lib_time
  use lib_log
  use lib_array
  use lib_math
  use lib_io
  use c1_const
  implicit none
  private
  !-------------------------------------------------------------
  ! Public procedures
  !-------------------------------------------------------------
  public :: dist_earth
  public :: area_earth_rect

  public :: jNode2jPt
  public :: jPt2jNode

  public :: dataPath

  public :: slonlat
  public :: sBBox
  public :: sgxy
  public :: sMeshDomain
  public :: percent

  public :: set_modvar
  !-------------------------------------------------------------
  ! Private module variables
  !-------------------------------------------------------------
  character(CLEN_PROC), parameter :: MODNAM = 'c1_util'

  integer :: dgt_gxy = 0
  !-------------------------------------------------------------
  ! Interfaces
  !-------------------------------------------------------------
  interface area_earth_rect
    module procedure area_earth_rect__0d
    module procedure area_earth_rect__1d
  end interface
  !-------------------------------------------------------------
contains
!===============================================================
!
!===============================================================
real(8) function dist_earth(lon1, lat1, lon2, lat2) result(d)
  implicit none
  real(8), intent(in) :: lon1, lat1, lon2, lat2  ![deg]

  d = dist_ellips_hubeny(lon1*d2r, lat1*d2r, lon2*d2r, lat2*d2r, EARTH_E) * EARTH_R
end function dist_earth
!===============================================================
!
!===============================================================
function area_earth_rect__0d(lat1, lat2) result(a)
  implicit none
  real(8), intent(in) :: lat1, lat2  ![deg]
  real(8) :: a

  if( EARTH_E2 == 0.d0 )then
    a = area_sphere_rect(lat1*d2r, lat2*d2r) * EARTH_R**2
  else
    a = area_ellips_rect(lat1*d2r, lat2*d2r, EARTH_E2) * EARTH_R**2
  endif
end function area_earth_rect__0d
!===============================================================
!
!===============================================================
function area_earth_rect__1d(lat1, lat2) result(a)
  implicit none
  real(8), intent(in) :: lat1(:), lat2(:)  ![deg]
  real(8) :: a(size(lat1))

  if( EARTH_E2 == 0.d0 )then
    a = area_sphere_rect(lat1*d2r, lat2*d2r) * EARTH_R**2
  else
    a = area_ellips_rect(lat1*d2r, lat2*d2r, EARTH_E2) * EARTH_R**2
  endif
end function area_earth_rect__1d
!===============================================================
!
!===============================================================
!
!
!
!
!
!===============================================================
!
!===============================================================
integer function jNode2jPt(jNode, nPt) result(jPt)
  implicit none
  integer, intent(in) :: jNode, nPt

  if( jNode == 1 )then
    jPt = 1
  else
    jPt = nPt
  endif
end function jNode2jPt
!===============================================================
!
!===============================================================
integer function jPt2jNode(jPt) result(jNode)
  implicit none
  integer, intent(in) :: jPt

  if( jPt == 1 )then
    jNode = 1
  else
    jNode = 2
  endif
end function jPt2jNode
!===============================================================
!
!===============================================================
!
!
!
!
!
!===============================================================
!
!===============================================================
function dataPath(path) result(res)
  implicit none
  character(*), intent(in) :: path
  character(:), allocatable :: res

  allocate(character(1) :: res)
  if( index(path, trim(DIR_DATA)//'/') == 1 )then
    res = trim(path(len_trim(DIR_DATA)+2:))
  else
    res = trim(path)
  endif
end function dataPath
!===============================================================
!
!===============================================================
!
!
!
!
!
!===============================================================
!
!===============================================================
function slonlat(lon, lat, d) result(s)
  implicit none
  real(8), intent(in) :: lon, lat
  integer, intent(in), optional :: d
  character(:), allocatable :: s

  integer :: d_
  character(8) :: wfmt_lon, wfmt_lat

  d_ = 7
  if( present(d) ) d_ = d

  wfmt_lon = 'f'//str(d_+5)//'.'//str(d_)
  wfmt_lat = 'f'//str(d_+4)//'.'//str(d_)

  allocate(character(1) :: s)
  s = '('//str(lon,wfmt_lon)//','//str(lat,wfmt_lat)//')'
end function slonlat
!===============================================================
!
!===============================================================
function sBBox(&
    west, east, south, north, &
    dc, alon, alat, &
    d, b)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'sBBox'
  real(8), intent(in) :: west, east, south, north
  integer, intent(in), optional :: dc
  integer, intent(in), optional :: alon, alat
  character(*), intent(in), optional :: d
  character(*), intent(in), optional :: b
  character(:), allocatable :: sBBox

  integer :: dc_, alon_, alat_
  character(:), allocatable :: d_, b_, b2
  character(CLEN_WFMT) :: wfmt_lon, wfmt_lat

  dc_ = 7
  alon_ = 4
  alat_ = 3
  allocate(character(2) :: d_)
  d_ = ', '
  allocate(character(1) :: b_)
  b_ = '('
  if( present(dc) ) dc_ = dc
  if( present(alon) ) alon_ = alon
  if( present(alat) ) alat_ = alat
  if( present(d) ) d_ = d
  if( present(b) ) b_ = b

  selectcase( b_ )
  case( '' )
    b2 = ''
  case( '(' )
    b2 = ')'
  case( '[' )
    b2 = ']'
  case default
    call errend(ERROR_CODE__VALUE, 'b == '//str(b))
  endselect

  wfmt_lon = 'f'//str(dc_+alon_+1)//'.'//str(dc_)
  wfmt_lat = 'f'//str(dc_+alat_+1)//'.'//str(dc_)
  allocate(character(1) :: sBBox)
  sBBox = b_//str((/west,east/),wfmt_lon,d_)//d_//&
          str((/south,north/),wfmt_lat,d_)//b2
end function sBBox
!===============================================================
!
!===============================================================
function sgxy(gx, gy, d) result(s)
  implicit none
  integer, intent(in) :: gx, gy
  integer, intent(in), optional :: d
  character(:), allocatable :: s

  integer :: d_

  d_ = dgt_gxy
  if( present(d) ) d_ = d

  allocate(character(1) :: s)
  s = '('//str((/gx,gy/),d_,',')//')'
end function sgxy
!===============================================================
!
!===============================================================
function sMeshDomain(gxs, gxe, gys, gye, d) result(s)
  implicit none
  integer, intent(in) :: gxs, gxe, gys, gye
  integer, intent(in), optional :: d
  character(:), allocatable :: s

  integer :: d_

  d_ = dgt_gxy
  if( present(d) ) d_ = d

  allocate(character(1) :: s)
  s = '['//str((/gxs,gxe/),d_,':')//&
      ','//str((/gys,gye/),d_,':')//']'
end function sMeshDomain
!===============================================================
!
!===============================================================
function percent(x, d) result(s)
  implicit none
  real(8), intent(in) :: x
  integer, intent(in), optional :: d
  character(:), allocatable :: s

  integer :: d_

  d_ = 2
  if( present(d) ) d_ = d

  allocate(character(1+4+d_) :: s)
  write(s,"(sp,f"//str(4+d_)//"."//str(d_)//")") x*1d2
end function percent
!===============================================================
!
!===============================================================
!
!
!
!
!
!===============================================================
!
!===============================================================
subroutine set_modvar(dgt_gxy)
  implicit none
  integer, intent(in), optional :: dgt_gxy

  if( present(dgt_gxy) )then
    call set__dgt_gxy(dgt_gxy)
  endif
end subroutine set_modvar
!===============================================================
!
!===============================================================
subroutine set__dgt_gxy(d)
  implicit none
  integer, intent(in) :: d

  dgt_gxy = d
end subroutine set__dgt_gxy
!===============================================================
!
!===============================================================
end module c1_util
