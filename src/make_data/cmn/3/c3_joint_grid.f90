module c3_joint_grid
  use lib_const
  use lib_base
  use lib_log
  use lib_array
  use lib_math
  implicit none
  private
  !-------------------------------------------------------------
  ! Public procedures
  !-------------------------------------------------------------
  public :: calc_segment_mesh_intersections
  public :: calc_segment_vertmesh_intersections

  public :: conv_fdr_jflw2rri
  public :: conv_fdr_rri2jflw
  !-------------------------------------------------------------
  ! Private module variables
  !-------------------------------------------------------------
  character(CLEN_PROC), parameter :: MODNAM = 'c3_joint_grid'
  !-------------------------------------------------------------
  ! Inerfaces
  !-------------------------------------------------------------
  interface conv_fdr_jflw2rri
    module procedure conv_fdr_jflw2rri__2d
    module procedure conv_fdr_jflw2rri__1d
  end interface
  !-------------------------------------------------------------
contains
!===============================================================
! Calc. intersections of a segment and meshes
!===============================================================
subroutine calc_segment_mesh_intersections(&
  lon1, lat1, lon2, lat2, &
  n, lst_gx, lst_gy, lst_leng, &
  debug_this, info &
)
  use c1_grid, only: &
    apprx_isct_with_parallel
  use c2_jflw_const
  use c2_jflw_grid, only: &
    gys_of_lat, &
    gye_of_lat, &
    south_of_gy, &
    north_of_gy
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'calc_line_mesh_intersections'
  real(8), intent(in) :: lon1, lat1, lon2, lat2
  integer, intent(out) :: n
  integer, pointer :: lst_gx(:), lst_gy(:)  ! out
  real(8), pointer :: lst_leng(:)  ! out
  logical, intent(in) :: debug_this
  integer, intent(out) :: info

  integer :: gysouth, gynorth, igy
  real(8) :: clon1, clat1, clon2, clat2

  call logbgn(PRCNAM, MODNAM, '-p -x2')
  info = 0
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  n = 0
  allocate(lst_gx(4))
  allocate(lst_gy(4))
  allocate(lst_leng(4))

  ! north to south
  if( lat1 > lat2 )then
    gynorth = gys_of_lat(lat1)
    gysouth = gye_of_lat(lat2)

    if( debug_this )then
      call logmsg('y n2s '//str((/gynorth,gysouth/),DGT_GXY))
    endif

    if( gynorth > gysouth )then
      if( lat1 /= lat2 )then
        info = 1
        call errret(ERROR_CODE__CONDITION, 'gysouth < gynorth')
        return
      endif
      gynorth = gysouth
    endif

    do igy = gynorth, gysouth
      if( igy == gynorth )then
        clat1 = lat1
        clon1 = lon1
      else
        clat1 = clat2
        clon1 = clon2
      endif
      if( igy == gysouth )then
        clat2 = lat2
        clon2 = lon2
      else
        clat2 = south_of_gy(igy)
        clon2 = apprx_isct_with_parallel(lon1, lat1, lon2, lat2, clat2)
      endif

      call calc_segment_vertmesh_intersections(&
        lon1, lat1, lon2, lat2, &
        clon1, clat1, clon2, clat2, &
        n, lst_gx, lst_gy, lst_leng, &
        debug_this, igy, info &
      )
      if( info /= 0 )then
        call errret(msg='igy: '//str(igy)); return
      endif
    enddo  ! igy/

  ! south to north
  else
    gysouth = gye_of_lat(lat1)
    gynorth = gys_of_lat(lat2)

    if( debug_this )then
      call logmsg('y s2n '//str((/gysouth,gynorth/),DGT_GXY))
    endif

    if( gysouth < gynorth )then
      if( lat1 /= lat2 )then
        info = 1
        call errret(ERROR_CODE__CONDITION, 'gysouth < gynorth')
        return
      endif
      gynorth = gysouth
    endif

    do igy = gysouth, gynorth, -1
      if( igy == gysouth )then
        clat1 = lat1
        clon1 = lon1
      else
        clat1 = clat2
        clon1 = clon2
      endif
      if( igy == gynorth )then
        clat2 = lat2
        clon2 = lon2
      else
        clat2 = north_of_gy(igy)
        clon2 = apprx_isct_with_parallel(lon1, lat1, lon2, lat2, clat2)
      endif

      call calc_segment_vertmesh_intersections(&
        lon1, lat1, lon2, lat2, &
        clon1, clat1, clon2, clat2, &
        n, lst_gx, lst_gy, lst_leng, &
        debug_this, igy, info &
      )
      if( info /= 0 )then
        call errret(msg='igy: '//str(igy)); return
      endif
    enddo  ! igy
  endif

  call realloc(lst_gx, n, clear=.false.)
  call realloc(lst_gy, n, clear=.false.)
  call realloc(lst_leng, n, clear=.false.)
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end subroutine calc_segment_mesh_intersections
!===============================================================
! Calc. intersections of line and vertical lines of meshes
!===============================================================
subroutine calc_segment_vertmesh_intersections(&
  lon1, lat1, lon2, lat2, &
  clon1, clat1, clon2, clat2, &
  n, lst_gx, lst_gy, lst_leng, &
  debug, igy, info &
)
  use c1_grid, only: &
    apprx_isct_with_meridian
  use c1_util, only: &
    dist_earth
  use c2_jflw_const
  use c2_jflw_grid, only: &
    gxs_of_lon, &
    gxe_of_lon, &
    west_of_gx, &
    east_of_gx
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'calc_segment_vertmesh_intersections'
  real(8), intent(in) :: lon1, lat1, lon2, lat2  ! line edges
  real(8), intent(in) :: clon1, clat1, clon2, clat2  ! intersections with parallel
  integer, intent(inout) :: n
  integer, pointer :: lst_gx(:), lst_gy(:)  ! inout
  real(8), pointer :: lst_leng(:)  ! inout
  logical, intent(in) :: debug
  integer, intent(in) :: igy  ! for debugging
  integer, intent(out) :: info

  integer :: gx_west, gx_east, igx
  real(8) :: dlon1, dlat1, dlon2, dlat2
  real(8) :: leng

  ! west to east
  if( lon1 < lon2 )then
    gx_west = gxs_of_lon(clon1)
    gx_east = gxe_of_lon(clon2)
    if( debug )then
      call logmsg('y '//str(igy,DGT_GXY)//' x w2e '//str((/gx_west,gx_east/),DGT_GXY))
    endif

    do igx = gx_west, gx_east
      if( igx == gx_west )then
        dlon1 = clon1
        dlat1 = clat1
      else
        dlon1 = dlon2
        dlat1 = dlat2
      endif
      if( igx == gx_east )then
        dlon2 = clon2
        dlat2 = clat2
      else
        dlon2 = east_of_gx(igx)
        dlat2 = apprx_isct_with_meridian(lon1, lat1, lon2, lat2, dlon2)
      endif

      if( update() /= 0 )then
        call errret(mod=MODNAM, prc=PRCNAM); info = 1; return
      endif
    enddo  ! igx

  ! east to west
  else
    gx_west = gxs_of_lon(clon2)
    gx_east = gxe_of_lon(clon1)
    if( debug )then
      call logmsg('y '//str(igy,DGT_GXY)//' x e2w '//str((/gx_east,gx_west/),DGT_GXY))
    endif

    do igx = gx_east, gx_west, -1
      if( igx == gx_east )then
        dlon1 = clon1
        dlat1 = clat1
      else
        dlon1 = dlon2
        dlat1 = dlat2
      endif
      if( igx == gx_west )then
        dlon2 = clon2
        dlat2 = clat2
      else
        dlon2 = west_of_gx(igx)
        dlat2 = apprx_isct_with_meridian(lon1, lat1, lon2, lat2, dlon2)
      endif

      if( update() /= 0 )then
        call errret(mod=MODNAM, prc=PRCNAM); info = 1; return
      endif
    enddo  ! igx
  endif
!---------------------------------------------------------------
contains
!---------------------------------------------------------------
integer function update() result(info)
  implicit none

  info = 0

  leng = dist_earth(dlon1, dlat1, dlon2, dlat2)

  if( n > 0 )then
    if( lst_gx(n) == igx .and. lst_gy(n) == igy )then
      call add(lst_leng(n), leng)
      return
    endif

    if( abs(lst_gx(n) - igx) > 1 .or. &
        abs(lst_gy(n) - igy) > 1 )then
      call errret(ERROR_CODE__CONDITION, &
        'Discontinuity was found in the intersection. '//&
      '\n  meshisct#'//str(n)//' ('//str((/lst_gx(n),lst_gy(n)/),DGT_GXY,',')//')'//&
      '\n  meshisct#'//str(n+1)//' ('//str((/igx,igy/),DGT_GXY,',')//')')
      info = 1
      return
    endif
  endif

  if( size(lst_gx) == n )then
    call realloc(lst_gx, n*2, clear=.false.)
    call realloc(lst_gy, n*2, clear=.false.)
    call realloc(lst_leng, n*2, clear=.false.)
  endif

  call add(n)
  lst_gx(n) = igx
  lst_gy(n) = igy
  lst_leng(n) = leng
end function update
!---------------------------------------------------------------
end subroutine calc_segment_vertmesh_intersections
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
subroutine conv_fdr_jflw2rri__2d(fdr, fdr_rri)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'conv_fdr_jflw2rri__2d'
  integer(1), intent(in) :: fdr(:,:)
  integer(4), intent(out) :: fdr_rri(:,:)

  integer :: i

  call logbgn(PRCNAM, MODNAM, '-p -x2')
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  do i = 1, size(fdr,2)
    call conv_fdr_jflw2rri__1d(fdr(:,i), fdr_rri(:,i))
  enddo
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end subroutine conv_fdr_jflw2rri__2d
!===============================================================
!
!===============================================================
subroutine conv_fdr_jflw2rri__1d(fdr, fdr_rri)
  use c3_rri_const, only: &
    RRI_FDR__WEST      , &
    RRI_FDR__SOUTHWEST , &
    RRI_FDR__SOUTH     , &
    RRI_FDR__SOUTHEAST , &
    RRI_FDR__EAST      , &
    RRI_FDR__NORTHEAST , &
    RRI_FDR__NORTH     , &
    RRI_FDR__NORTHWEST , &
    RRI_FDR__RIVERMOUTH, &
    RRI_FDR__MISS      
  use c2_jflw_const, only: &
    FDR__WEST      , &
    FDR__SOUTHWEST , &
    FDR__SOUTH     , &
    FDR__SOUTHEAST , &
    FDR__EAST      , &
    FDR__NORTHEAST , &
    FDR__NORTH     , &
    FDR__NORTHWEST , &
    FDR__RIVERMOUTH, &
    FDR__INLAND    , &
    FDR__MISS
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'conv_fdr_jflw2rri__1d'
  integer(1), intent(in) :: fdr(:)
  integer(4), intent(out) :: fdr_rri(:)

  integer :: i

  do i = 1, size(fdr)
    selectcase( fdr(i) )
    case( FDR__WEST )
      fdr_rri(i) = RRI_FDR__WEST
    case( FDR__SOUTHWEST )
      fdr_rri(i) = RRI_FDR__SOUTHWEST
    case( FDR__SOUTH )
      fdr_rri(i) = RRI_FDR__SOUTH
    case( FDR__SOUTHEAST )
      fdr_rri(i) = RRI_FDR__SOUTHEAST
    case( FDR__EAST )
      fdr_rri(i) = RRI_FDR__EAST
    case( FDR__NORTHEAST )
      fdr_rri(i) = RRI_FDR__NORTHEAST
    case( FDR__NORTH )
      fdr_rri(i) = RRI_FDR__NORTH
    case( FDR__NORTHWEST )
      fdr_rri(i) = RRI_FDR__NORTHWEST
    case( FDR__RIVERMOUTH, &
          FDR__INLAND )
      fdr_rri(i) = RRI_FDR__RIVERMOUTH
    case( FDR__MISS )
      fdr_rri(i) = RRI_FDR__MISS
    case default
      call errend(ERROR_CODE__VALUE, 'fdr == '//str(fdr(i)), &
                  MODNAM, PRCNAM)
    endselect
  enddo
end subroutine conv_fdr_jflw2rri__1d
!===============================================================
!
!===============================================================
subroutine conv_fdr_rri2jflw(fdr_rri, fdr)
  use c3_rri_const, only: &
    RRI_FDR__WEST      , &
    RRI_FDR__SOUTHWEST , &
    RRI_FDR__SOUTH     , &
    RRI_FDR__SOUTHEAST , &
    RRI_FDR__EAST      , &
    RRI_FDR__NORTHEAST , &
    RRI_FDR__NORTH     , &
    RRI_FDR__NORTHWEST , &
    RRI_FDR__RIVERMOUTH, &
    RRI_FDR__MISS      
  use c2_jflw_const, only: &
    FDR__WEST      , &
    FDR__SOUTHWEST , &
    FDR__SOUTH     , &
    FDR__SOUTHEAST , &
    FDR__EAST      , &
    FDR__NORTHEAST , &
    FDR__NORTH     , &
    FDR__NORTHWEST , &
    FDR__RIVERMOUTH, &
    FDR__MISS
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'conv_fdr_rri2jflw'
  integer(4), intent(in)  :: fdr_rri(:,:)
  integer(1), intent(out) :: fdr(:,:)

  integer :: igx, igy

  call logbgn(PRCNAM, MODNAM, '-p')
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  do igy = 1, size(fdr_rri,2)
  do igx = 1, size(fdr_rri,1)
    selectcase( fdr_rri(igx,igy) )
    case( RRI_FDR__EAST )
      fdr(igx,igy) = FDR__EAST
    case( RRI_FDR__SOUTHEAST )
      fdr(igx,igy) = FDR__SOUTHEAST
    case( RRI_FDR__SOUTH )
      fdr(igx,igy) = FDR__SOUTH
    case( RRI_FDR__SOUTHWEST )
      fdr(igx,igy) = FDR__SOUTHWEST
    case( RRI_FDR__WEST )
      fdr(igx,igy) = FDR__WEST
    case( RRI_FDR__NORTHWEST )
      fdr(igx,igy) = FDR__NORTHWEST
    case( RRI_FDR__NORTH )
      fdr(igx,igy) = FDR__NORTH
    case( RRI_FDR__NORTHEAST )
      fdr(igx,igy) = FDR__NORTHEAST
    case( RRI_FDR__RIVERMOUTH )
      fdr(igx,igy) = FDR__RIVERMOUTH
    case( RRI_FDR__MISS )
      fdr(igx,igy) = FDR__MISS
    case default
      call errend(ERROR_CODE__VALUE, 'fdr_rri == '//str(fdr_rri(igx,igy)))
    endselect
  enddo
  enddo
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end subroutine conv_fdr_rri2jflw
!===============================================================
!
!===============================================================
end module c3_joint_grid
