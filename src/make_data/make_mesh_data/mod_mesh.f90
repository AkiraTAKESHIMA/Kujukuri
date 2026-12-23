module mod_mesh
  use lib_const
  use lib_base
  use lib_log
  use lib_util
  use lib_array
  use lib_math
  use lib_io
  use c1_const
  use c1_util
  use c2_strnk_const
  use c2_strnk_type, only: &
    cmn_node_    , &
    cmn_meshisct_, &
    cmn_channel_ , &
    cmn_network_
  use c3_joint_const
  implicit none
  private
  !-------------------------------------------------------------
  ! Public procedures
  !-------------------------------------------------------------
  public :: calcMeshIntersections
  public :: makeHiresNetworkMask
  public :: trimCatm
  !-------------------------------------------------------------
  ! Private module variables
  !-------------------------------------------------------------
  character(CLEN_PROC), parameter :: MODNAM = 'mod_mesh'
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  type, extends(cmn_node_) :: node_
  end type

  type, extends(cmn_meshisct_) :: meshisct_
  end type

  type, extends(cmn_channel_) :: channel_
    type(node_), pointer :: node(:)
    type(meshisct_) :: meshisct
  end type

  type, extends(cmn_network_) :: network_
    integer :: info
    type(channel_), pointer :: channel(:)
    real(8) :: leng
    real(8) :: west, east, south, north
    type(meshisct_) :: meshisct
  end type
  !-------------------------------------------------------------
contains
!===============================================================
!
!===============================================================
subroutine calcMeshIntersections(resl, id)
  use c2_jflw_const, &
    set_resolution => set_resolution
  use c2_strnk_io, only: &
    get_f_lst_networks_channel
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'calcMeshIntersections'
  character(*), intent(in) :: resl
  character(*), intent(in) :: id

  character(DGT_NWKID) :: id_
  integer :: nNwk, iNwk
  integer :: info

  character(CLEN_PATH) :: f
  integer :: un
  character :: c_

  call logbgn(PRCNAM, MODNAM)
  !-------------------------------------------------------------
  ! Setup J-FlwDir grid
  !-------------------------------------------------------------
  call set_resolution(resl)
  !-------------------------------------------------------------
  ! Run
  !-------------------------------------------------------------
  if( id == '' )then
    f = get_f_lst_networks_channel()
    call logmsg('Reading '//dataPath(f))
    open(newunit=un, file=f, status='old')
    read(un,*) c_, nNwk
    read(un,*)
    do iNwk = 1, nNwk
      read(un,*) c_, id_, info
      call core(id_)
    enddo
    close(un)
  else
    info = 0
    call core(id)
  endif
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
!---------------------------------------------------------------
contains
!---------------------------------------------------------------
subroutine core(id)
  implicit none
  character(*), intent(in) :: id

  call logmsg('Network '//str(id))
  call calcMeshIntersections__core(resl, id)
end subroutine core
!---------------------------------------------------------------
end subroutine calcMeshIntersections
!===============================================================
!
!===============================================================
subroutine calcMeshIntersections__core(resl, id)
  use c1_grid, only: &
    apprx_isct_with_meridian, &
    apprx_isct_with_parallel
  use c2_jflw_const
  use c2_jflw_grid, only: &
    gxs_of_lon , &
    gxe_of_lon , &
    gys_of_lat , &
    gye_of_lat , &
    west_of_gx , &
    east_of_gx , &
    south_of_gy, &
    north_of_gy
  use c2_strnk_io, only: &
    read_network          , &
    get_f_network_channel , &
    write_network_meshisct
  use c2_strnk_util, only: &
    clear_cmn_network
  use c3_joint_const
  use c3_joint_geometry, only: &
    calc_segment_mesh_intersection
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'calcMeshIntersections__core'
  character(*), intent(in) :: resl
  character(*), intent(in) :: id

  type(cmn_network_) :: cmnnwk
  type(network_) :: nwk
  type(channel_), pointer :: ch
  type(meshisct_), pointer :: ci
  type(meshisct_) :: mi
  integer :: jCh
  integer :: jPt
  integer :: xs, xe, ys, ye
  integer :: nMesh_tmp
  real(8) :: leng_nwk, leng_isct

  integer :: info

  integer :: jCh_debug = 0
  logical :: debug_this

  call logbgn(PRCNAM, MODNAM, '-p')
  !-------------------------------------------------------------
  ! Read StrRank network data
  !-------------------------------------------------------------
  allocate(character(1) :: cmnnwk%id)
  cmnnwk%id = id

  call read_network(cmnnwk, info)
  if( info /= 0 )then
    call clear_cmn_network(cmnnwk)
    call logret(PRCNAM, MODNAM)
    return
  endif

  call copy_network_cmn2local(cmnnwk, nwk)

  call clear_cmn_network(cmnnwk)
  !-------------------------------------------------------------
  ! Calc. intersection
  !-------------------------------------------------------------
  leng_nwk = 0.d0
  leng_isct = 0.d0

  do jCh = 1, nwk%nCh
    debug_this = jCh == jCh_debug

    ch => nwk%channel(jCh)
    ci => ch%meshisct

    xs = gxs_of_lon(minval(ch%node(:)%lon))
    xe = gxe_of_lon(maxval(ch%node(:)%lon))
    ys = gys_of_lat(maxval(ch%node(:)%lat))
    ye = gye_of_lat(minval(ch%node(:)%lat))
    nMesh_tmp = (xe - xs + 1) * (ye - ys + 1) * 4
    if( nMesh_tmp < 0 )then
      call errend(ERROR_CODE__VALUE, 'nMesh_tmp == '//str(nMesh_tmp))
    endif
    allocate(ci%gx(nMesh_tmp))
    allocate(ci%gy(nMesh_tmp))
    allocate(ci%val(nMesh_tmp))
    ci%n = 0

    if( debug_this )then
      call logmsg('ch#'//str(jCh)//' n '//str(ch%n))
      call logmsg('  x '//str((/xs,xe/),' - ')//' y '//str((/ys,ye/),' - '))
    endif

    mi%n = 0
    nullify(mi%gx, mi%gy, mi%val)

    do jPt = 1, ch%n-1
      if( debug_this )then
        call logmsg('pt#'//str(jPt)//' '//&
          slonlat(ch%lon(jPt),ch%lat(jPt))//' - '//slonlat(ch%lon(jPt+1),ch%lat(jPt+1)))
      endif

      call calc_segment_mesh_intersection(&
        ch%lon(jPt), ch%lat(jPt), ch%lon(jPt+1), ch%lat(jPt+1), &
        mi%n, mi%gx, mi%gy, mi%val, &
        debug_this, info &
      )
      if( info /= 0 )then
        call errend(msg='jCh: '//str(jCh)//' jPt: '//str(jPt))
      endif

      if( mi%n == 0 ) cycle

      if( ci%n > 0 )then
        if( ci%gx(ci%n) == mi%gx(mi%n) .and. ci%gy(ci%n) == mi%gy(mi%n) )then
          call add(ci%val(ci%n), mi%val(1))
          mi%gx(:mi%n-1) = mi%gx(2:mi%n)
          mi%gy(:mi%n-1) = mi%gy(2:mi%n)
          mi%val(:mi%n-1) = mi%val(2:mi%n)
          call add(mi%n, -1)
          if( mi%n == 0 ) cycle
        endif
      endif

      if( size(ci%gx) < ci%n+mi%n )then
        call realloc(ci%gx, (ci%n+mi%n)*2, clear=.false.)
        call realloc(ci%gy, (ci%n+mi%n)*2, clear=.false.)
        call realloc(ci%val, (ci%n+mi%n)*2, clear=.false.)
      endif
      ci%gx(ci%n+1:ci%n+mi%n) = mi%gx(:mi%n)
      ci%gy(ci%n+1:ci%n+mi%n) = mi%gy(:mi%n)
      ci%val(ci%n+1:ci%n+mi%n) = mi%val(:mi%n)
      call add(ci%n, mi%n)

      mi%n = 0
      call realloc(mi%gx, 0)
      call realloc(mi%gy, 0)
      call realloc(mi%val, 0)
    enddo  ! jPt/

    if( ci%n == 0 )then
      call logmsg('ch#'//str(jCh))
      call logmsg('  '//slonlat(ch%node(1)%lon,ch%node(1)%lat)//&
                  ' - '//slonlat(ch%node(2)%lon,ch%node(2)%lat))
      call logmsg('  x '//str((/xs,xe/),' - ')//' y '//str((/ys,ye/),' - '))
      call logmsg('  n '//str(ci%n))
    endif
    call realloc(ci%gx, ci%n, clear=.false.)
    call realloc(ci%gy, ci%n, clear=.false.)
    call realloc(ci%val, ci%n, clear=.false.)

    call add(leng_isct, sum(ci%val))

    do jPt = 1, ch%n-1
      call add(leng_nwk, dist_earth(&
        ch%lon(jPt), ch%lat(jPt), ch%lon(jPt+1), ch%lat(jPt+1) &
      ) )
    enddo  ! jPt/
  enddo  ! jCh/

  call logmsg('Length nwk: '//str(leng_nwk,'es20.13')//&
    ' isct: '//str(leng_isct,'es20.13')//&
    ' (err: '//str((leng_isct-leng_nwk)/leng_nwk*1d2,'f10.5')//' %)')
  !-------------------------------------------------------------
  ! Output
  !-------------------------------------------------------------
  call copy_meshisct_local2cmn(nwk, cmnnwk)

  call write_network_meshisct(MESHTYPE__JFLW, resl, cmnnwk)

  call clear_cmn_network(cmnnwk)
  !-------------------------------------------------------------
  ! Clear
  !-------------------------------------------------------------
  nullify(ch)
  deallocate(nwk%channel)
  nwk%nCh = 0
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end subroutine calcMeshIntersections__core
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
subroutine makeHiresNetworkMask(id)
  use c2_jflw_const, only: &
    set_resolution, &
    DGT_GXY
  use c2_jflw_grid, only: &
    west_of_gx , &
    east_of_gx , &
    south_of_gy, &
    north_of_gy
  use c2_strnk_io, only: &
    get_f_lst_networks_channel, &
    get_f_lst_networks_mesh
  implicit none
  character(CLEN_PATH), parameter :: PRCNAM = 'makeHiresNetworkMask'
  character(*), intent(in) :: id

  type(network_), pointer :: lst_nwk(:), nwk
  integer :: gxs, gxe, gys, gye
  integer :: n, i
  real(8) :: west, east, south, north

  character(CLEN_PATH) :: f
  integer :: un
  character :: c_

  call logbgn(PRCNAM, MODNAM)
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  f = get_f_lst_networks_channel()
  call logmsg('Reading '//dataPath(f))
  open(newunit=un, file=f, status='old')
  read(un,*) c_, n
  allocate(lst_nwk(n))

  read(un,*)
  do i = 1, n
    nwk => lst_nwk(i)
    allocate(character(DGT_NWKID) :: nwk%id)
    read(un,*) c_, nwk%id, nwk%info, nwk%nCh, nwk%leng
  enddo
  close(un)
  !-------------------------------------------------------------
  ! Setup J-FlwDir mesh
  !-------------------------------------------------------------
  call set_resolution(RESOLUTION__1SEC)
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  if( id == '' )then
    f = get_f_lst_networks_mesh(RESOLUTION__1SEC)
    call logmsg('Writing '//dataPath(f))
    open(newunit=un, file=f, status='replace')
    write(un,"(a)") 'networks '//str(n)
    write(un,"(a)") 'i id gxs gxe gys gye west east south north'

    do i = 1, n
      call makeHiresNetworkMask__core(&
        lst_nwk, i, &
        gxs, gxe, gys, gye &
      )
      if( lst_nwk(i)%info == 0 )then
        west = west_of_gx(gxs)
        east = east_of_gx(gxe)
        south = south_of_gy(gye)
        north = north_of_gy(gys)
      else
        west = 0.d0
        east = 0.d0
        south = 0.d0
        north = 0.d0
      endif

      write(un,"(a)") &
          str(i,dgt(n))//' '//str(lst_nwk(i)%id)//' '//&
          str((/gxs,gxe,gys,gye/),DGT_GXY)//' '//&
          sBBox(west, east, south, north, d=' ', b='')
    enddo  ! i/

    close(un)
    call logmsg('Saved '//dataPath(f))
  else
    call logmsg('====== DEBUG MODE ======')

    do i = 1, n
      if( lst_nwk(i)%id == id )then
        call makeHiresNetworkMask__core(&
          lst_nwk, i, &
          gxs, gxe, gys, gye &
        )
        exit
      endif
    enddo  ! i/
  endif
  !-------------------------------------------------------------
  deallocate(lst_nwk)
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end subroutine makeHiresNetworkMask
!===============================================================
!
!===============================================================
subroutine makeHiresNetworkMask__core(&
  lst_nwk, jNwk_self, &
  gxs, gxe, gys, gye &
)
  use c2_jflw_const
  use c2_jflw_grid, only: &
    west_of_gx , &
    east_of_gx , &
    south_of_gy, &
    north_of_gy, &
    is_fdr_land, &
    get_nextxy
  use c2_jflw_io, only: &
    read_map_from_tile
  use c2_strnk_io, only: &
    write_network_mesh_domain, &
    get_f_network_channel    , &
    read_network_meshisct, &
    get_f_network_mesh       
  use c2_strnk_util, only: &
    clear_cmn_network
  implicit none
  character(CLEN_PATH), parameter :: PRCNAM = 'makeHiresNetworkMask__core'
  type(network_), intent(inout), target :: lst_nwk(:)
  integer, intent(in) :: jNwk_self
  integer, intent(out) :: gxs, gxe, gys, gye

  type(cmn_network_) :: cmnnwk
  type(network_), pointer :: nwk, nwk_self
  type(meshisct_), pointer :: isct_self
  integer :: nNwk

  integer :: iPix
  integer :: nEdgePix
  integer, pointer :: lst_gx(:), lst_gy(:)
  integer, pointer :: lst_gx_edge(:), lst_gy_edge(:)

  integer :: gxs_next, gxe_next, gys_next, gye_next
  integer :: gxs_outer, gxe_outer, gys_outer, gye_outer
  integer :: igx, igy
  integer :: gxy_ext
  integer(1), pointer :: fdrmap(:,:)
  integer(1), pointer :: nwkmap(:,:)
  logical :: is_ok
  integer :: info

  character(CLEN_PATH) :: f

  call logbgn(PRCNAM, MODNAM)
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  nNwk = size(lst_nwk)

  nwk_self => lst_nwk(jNwk_self)
  call logmsg('Network '//str(nwk_self%id))
  if( nwk_self%info /= 0 )then
    call logmsg('info /= 0. return')
    gxs = 0
    gxe = 0
    gys = 0
    gye = 0

    call logret(PRCNAM, MODNAM)
    return
  endif
  !-------------------------------------------------------------
  ! Load network-mesh intersection data
  !-------------------------------------------------------------
  call logent('Loading network-mesh intersection data')

  allocate(character(1) :: cmnnwk%id)
  cmnnwk%id = nwk_self%id

  call read_network_meshisct(MESHTYPE__JFLW, RESOLUTION__1SEC, cmnnwk, info)
  if( info /= 0 )then
    call logret(PRCNAM, MODNAM)
    return
  endif

  call copy_meshisct_cmn2local(cmnnwk, nwk_self)

  call clear_cmn_network(cmnnwk)

  call aggregate_network_meshisect(nwk_self)

  call logext()
  !-------------------------------------------------------------
  ! Init. nwkmap
  !-------------------------------------------------------------
  call logent('Initializing network mesh')

  isct_self => nwk_self%meshisct
  gxs = isct_self%gxs
  gxe = isct_self%gxe
  gys = isct_self%gys
  gye = isct_self%gye

  gxy_ext = max(max(gxe-gxs+1, gye-gys+1) / 20, 10)
  gxs_next = max(gxs - gxy_ext, 1)
  gxe_next = min(gxe + gxy_ext, NGX)
  gys_next = max(gys - gxy_ext, 1)
  gye_next = min(gye + gxy_ext, NGY)

  gxs_outer = max(gxs_next - 1, 1)
  gxe_outer = min(gxe_next + 1, NGX)
  gys_outer = max(gys_next - 1, 1)
  gye_outer = min(gye_next + 1, NGY)

  call logmsg('Inner ['//str((/gxs,gxe/),DGT_GXY,':')//&
                    ','//str((/gys,gye/),DGT_GXY,':')//']')
  call logmsg('Outer ['//str((/gxs_outer,gxe_outer/),DGT_GXY,':')//&
                    ','//str((/gys_outer,gye_outer/),DGT_GXY,':')//']')

  allocate(nwkmap(gxs_outer:gxe_outer,gys_outer:gye_outer))
  nwkmap(:,:) = NWKMESHREL__UNKNOWN

  allocate(fdrmap(gxs_outer:gxe_outer,gys_outer:gye_outer))
  call read_map_from_tile(&
    RESOLUTION__1SEC, 'dir', DTYPE_INT1, FDR__MISS, &
    gxs_outer, gys_outer, &
    fdrmap &
  )

  where( fdrmap == FDR__MISS )
    nwkmap = NWKMESHREL__OCEAN
  endwhere

  allocate(lst_gx((gye_outer-gys_outer+1)+(gxe_outer+gxs_outer+1)))
  allocate(lst_gy((gye_outer-gys_outer+1)+(gxe_outer+gxs_outer+1)))

  call logext()
  !-------------------------------------------------------------
  ! Aggregate intersections of channels
  !-------------------------------------------------------------
!  call logent('Aggregating intersections of channels')
!
!  do jNwk = 1, nNwk
!    if( jNwk == jNwk_self ) cycle
!    nwk => lst_nwk(jNwk)
!    meshisct => nwk%meshisct
!
!    if( meshisct%gxe < gxs_outer .or. gxe_outer < meshisct%gxs .or. &
!        meshisct%gye < gys_outer .or. gye_outer < meshisct%gys ) cycle
!
!    !call logmsg('nwk '//str(nwk%id)//&
!    !    ' ('//str((/nwk%west,nwk%east/),'f12.7',',')//&
!    !     ','//str((/nwk%south,nwk%north/),'f11.7',',')//')'//&
!    !     ' nCh: '//str(nwk%nCh))
!
!    if( meshisct%n == 0 )then
!      call read_isct_with_mesh(nwk)
!    endif
!
!    do iPix = 1, meshisct%n
!      if( meshisct%gx(iPix) < gxs_outer .or. gxe_outer < meshisct%gx(iPix) .or. &
!          meshisct%gy(iPix) < gys_outer .or. gye_outer < meshisct%gy(iPix) ) cycle
!      nwkmap(meshisct%gx(iPix),meshisct%gy(iPix)) = NWKMESHREL__ISCT_OTHER
!    enddo  ! iPix/
!  enddo  ! jNwk/
!
!  do iPix = 1, isct_self%n
!    nwkmap(isct_self%gx(iPix),isct_self%gy(iPix)) = NWKMESHREL__ISCT
!  enddo  ! iPix/
!
!  call logext()
  !-------------------------------------------------------------
  ! Get the domain that includes nwk mesh
  !-------------------------------------------------------------
  call logent('Getting the domain that includes the network mesh')

  do iPix = 1, isct_self%n
    nwkmap(isct_self%gx(iPix),isct_self%gy(iPix)) = NWKMESHREL__ISCT
  enddo  ! iPix/

  is_ok = .false.
  do while( .not. is_ok )
    !gxs = 0
    !gxe = 0
    !gys = 0
    !gye = 0
    do while( gxs_next /= gxs .or. gxe_next /= gxe .or. &
              gys_next /= gys .or. gye_next /= gye )
      gxs = gxs_next
      gxe = gxe_next
      gys = gys_next
      gye = gye_next
      call logmsg('['//str((/gxs,gxe/),DGT_GXY,':')//','//str((/gys,gye/),DGT_GXY,':')//']')

      gxs_outer = gxs - 1
      gxe_outer = gxe + 1
      gys_outer = gys - 1
      gye_outer = gye + 1

      if( size(fdrmap,1) /= gxe_outer - gxs_outer + 1 .or. &
          size(fdrmap,2) /= gye_outer - gys_outer + 1 )then
        call realloc(fdrmap, (/gxs_outer,gys_outer/), (/gxe_outer,gye_outer/), clear=.true.)
        call read_map_from_tile(&
          RESOLUTION__1SEC, 'dir', DTYPE_INT1, FDR__MISS, &
          gxs_outer, gys_outer, &
          fdrmap &
        )

        call realloc(nwkmap, (/gxs_outer,gys_outer/), (/gxe_outer,gye_outer/), &
                     clear=.false., fill=NWKMESHREL__UNKNOWN)
      endif

      ! upper left
      if( reached_nwk(gxs, gys) )then
        gxs_next = gxs - gxy_ext
        gys_next = gys - gxy_ext
      endif
      ! lower right
      if( reached_nwk(gxe, gye) )then
        gxe_next = gxe + gxy_ext
        gye_next = gye + gxy_ext
      endif
      ! lower left
      if( gxs_next == gxs .or. gye_next == gye )then
        if( reached_nwk(gxs, gye) )then
          gxs_next = gxs - gxy_ext
          gye_next = gye + gxy_ext
        endif
      endif
      ! upper right
      if( gxe_next == gxe .or. gys_next == gys )then
        if( reached_nwk(gxe, gys) )then
          gxe_next = gxe + gxy_ext
          gys_next = gys - gxy_ext
        endif
      endif
      ! upper side
      if( gys_next == gys )then
        do igx = gxs, gxe
          if( reached_nwk(igx, gys) )then
            gys_next = gys - gxy_ext
            exit
          endif
        enddo  ! igx/
      endif
      ! lower side
      if( gye_next == gye )then
        do igx = gxs, gxe
          if( reached_nwk(igx, gye) )then
            gye_next = gye + gxy_ext
            exit
          endif
        enddo  ! igx/
      endif
      ! left side
      if( gxs_next == gxs )then
        do igy = gys+1, gye-1
          if( reached_nwk(gxs, igy) )then
            gxs_next = gxs - gxy_ext
            exit
          endif
        enddo  ! igy/
      endif
      ! right side
      if( gxe_next == gxe )then
        do igy = gys+1, gye-1
          if( reached_nwk(gxe, igy) )then
            gxe_next = gxe + gxy_ext
            exit
          endif
        enddo  ! igy/
      endif
    enddo  ! while gxs_next /= gxs .or. gxe_next /= gxe .or. &
           !       gys_next /= gys .or. gye_next /= gye 

    is_ok = .true.
    loop_outer_horizontal:&
    do igy = gys_outer, gye_outer, gye_outer-gys_outer+1
    do igx = gxs_outer, gxe_outer
      if( reached_nwk(igx, igy) )then
        is_ok = .false.
        exit loop_outer_horizontal
      endif
    enddo  ! igx/
    enddo &! igy/
    loop_outer_horizontal
    loop_outer_vertical:&
    do igy = gys_outer+1, gye_outer-1
    do igx = gxs_outer, gxe_outer, gxe_outer-gxs_outer+1
      if( reached_nwk(igx, igy) )then
        is_ok = .false.
        exit loop_outer_vertical
      endif
    enddo  ! igx/
    enddo &! igy/
    loop_outer_vertical

    gxs_next = max(gxs_next - gxy_ext, 1)
    gxe_next = min(gxe_next + gxy_ext, NGX)
    gys_next = max(gys_next - gxy_ext, 1)
    gye_next = min(gye_next + gxy_ext, NGY)
  enddo  ! while .not. is_ok

  !call logmsg('('//str((/gxe_outer-gxs_outer+1,gye_outer-gys_outer+1/),&
  !            dgt(maxval(shape(nwkmap))),',')//') '//&
  !            '['//str((/gxs_outer,gxe_outer/),DGT_GXY,':')//&
  !            ','//str((/gys_outer,gye_outer/),DGT_GXY,':')//']')
  !call logmsg(sBBox(west_of_gx(gxs_outer),east_of_gx(gxe_outer),&
  !            south_of_gy(gye_outer),north_of_gy(gys_outer)))
  !call wbin(nwkmap, 'tmp/nwkmap.bin', replace=.true.)

  call logext()
  !-------------------------------------------------------------
  ! Fill the map with the valid status
  !
  ! -- All elements of $nwkmap may be less than 0, which means
  !    no channel intersects with land cells.
  !-------------------------------------------------------------
  call logent('Filling the map with the valid status')

  do igy = gys, gye
  do igx = gxs, gxe
    if( .not. is_fdr_land(fdrmap(igx,igy)) )then
      nwkmap(igx,igy) = NWKMESHREL__OCEAN
    elseif( nwkmap(igx,igy) == NWKMESHREL__UNKNOWN )then
      is_ok = reached_nwk(igx, igy)
    endif
  enddo  ! igx/
  enddo  ! igy/

  do iPix = 1, isct_self%n
    nwkmap(isct_self%gx(iPix),isct_self%gy(iPix)) = NWKMESHREL__ISCT
  enddo  ! iPix/

  !print*, gxe-gxs+1, gye-gys+1
  !call wbin(nwkmap(gxs:gxe,gys:gye), 'tmp/nwkmap.bin', replace=.true.)

  if( any(nwkmap(gxs:gxe,gys:gye) == NWKMESHREL__UNKNOWN) )then
    call errend(ERROR_CODE__CONDITION, 'any(nwkmap == UNKNOWN)')
  endif

  call logext()
  !-------------------------------------------------------------
  ! Get the outer edge
  !-------------------------------------------------------------
  call logent('Getting the outer edge of network mesh')

  nEdgePix = max(gxe_outer-gxs_outer+1, gye_outer-gys_outer+1) * 4
  allocate(lst_gx_edge(nEdgePix))
  allocate(lst_gy_edge(nEdgePix))
  !print*, gxs_outer, gxe_outer, gys_outer, gye_outer

  nEdgePix = 0
  do igy = gys_outer+1, gye_outer-1
  do igx = gxs_outer+1, gxe_outer-1
    if( nwkmap(igx,igy) <= 0_1 ) cycle

    if( all(nwkmap(igx-1:igx+1,igy-1:igy+1) > 0_1) ) cycle

    if( nEdgePix == size(lst_gx_edge) )then
      call realloc(lst_gx_edge, nEdgePix*2, clear=.false.)
      call realloc(lst_gy_edge, nEdgePix*2, clear=.false.)
    endif
    call add(nEdgePix)
    lst_gx_edge(nEdgePix) = igx
    lst_gy_edge(nEdgePix) = igy
  enddo  ! igx/
  enddo  ! igy/

  call realloc(lst_gx_edge, nEdgePix, clear=.false.)
  call realloc(lst_gy_edge, nEdgePix, clear=.false.)
  call logmsg('# of edge pixels: '//str(nEdgePix))

  !call wbin(lst_gx_edge, 'tmp/edge_x.bin', replace=.true.)
  !call wbin(lst_gy_edge, 'tmp/edge_y.bin', replace=.true.)

  call realloc(lst_gx_edge, 0)
  call realloc(lst_gy_edge, 0)

  call logext()
  !-------------------------------------------------------------
  ! Output
  !-------------------------------------------------------------
  call logent('Outputting')

  call logmsg('Mesh ('//str((/gxe-gxs+1,gye-gys+1/),dgt(maxval(shape(nwkmap))),', ')//') '//&
              '['//str((/gxs,gxe/),DGT_GXY,':')//&
              ','//str((/gys,gye/),DGT_GXY,':')//']')
  call logmsg('BBox '//sBBox(west_of_gx(gxs),east_of_gx(gxe),south_of_gy(gye),north_of_gy(gys)))

  call write_network_mesh_domain(&
    RESOLUTION__1SEC, nwk_self%id, &
    gxe-gxs+1, gye-gys+1, gxs, gxe, gys, gye, &
    west_of_gx(gxs), east_of_gx(gxe), south_of_gy(gye), north_of_gy(gys) &
  )

  f = get_f_network_mesh(RESOLUTION__1SEC, 'rel', nwk_self%id)
  call logmsg('Writing '//dataPath(f))
  call wbin(nwkmap(gxs:gxe,gys:gye), f, replace=.true.)

  call logext()
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  nullify(nwk)
  nullify(nwk_self)
  deallocate(nwkmap)
  deallocate(fdrmap)
  deallocate(lst_gx)
  deallocate(lst_gy)
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
!---------------------------------------------------------------
contains
!---------------------------------------------------------------
!
!---------------------------------------------------------------
subroutine aggregate_network_meshisect(nwk)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'IP__aggregate_network_meshisect'
  type(network_), intent(inout), target :: nwk

  type(meshisct_), pointer :: ni, ci
  integer :: jCh, nCh
  integer :: is, ie, iis, iie, imax
  integer, allocatable :: arg(:)
  character(CLEN_PATH) :: f
  integer :: un

  call logbgn(PRCNAM, MODNAM, '-p -x2')
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  ni => nwk%meshisct
  ni%n = sum(nwk%channel(:)%meshisct%n)
  call logmsg('Total # of cells: '//str(ni%n))
  allocate(ni%gx(ni%n))
  allocate(ni%gy(ni%n))
  allocate(ni%val(ni%n))
  ni%n = 0
  do jCh = 1, nwk%nCh
    ci => nwk%channel(jCh)%meshisct
    ni%gx(ni%n+1:ni%n+ci%n) = ci%gx(:)
    ni%gy(ni%n+1:ni%n+ci%n) = ci%gy(:)
    ni%val(ni%n+1:ni%n+ci%n) = ci%val(:)
    call add(ni%n, ci%n)
  enddo  ! jCh

  allocate(arg(ni%n))
  call argsort(ni%gx, arg)
  call sort(ni%gx, arg)
  call sort(ni%gy, arg)
  call sort(ni%val, arg)

  imax = ni%n
  ni%n = 0
  ie = 0
  do while( ie < imax )
    is = ie + 1
    ie = is
    do while( ie < imax )
      if( ni%gx(ie+1) /= ni%gx(is) ) exit
      ie = ie + 1
    enddo

    if( any(ni%gx(is:ie) /= ni%gx(is)) )then
      call errend(ERROR_CODE__CONDITION, 'Sorting failed (1)')
    endif
    call argsort(ni%gy(is:ie), arg(is:ie))
    call sort(ni%gy(is:ie), arg(is:ie))
    call sort(ni%val(is:ie), arg(is:ie))

    iie = is - 1
    do while( iie < ie )
      iis = iie + 1
      iie = iis
      do while( iie < ie )
        if( ni%gy(iie+1) /= ni%gy(iis) ) exit
        iie = iie + 1
      enddo
      if( any(ni%gy(iis:iie) /= ni%gy(iis)) )then
        call errend(ERROR_CODE__CONDITION, 'Sorting failed (2)')
      endif

      call add(ni%n)
      ni%gx(ni%n) = ni%gx(iis)
      ni%gy(ni%n) = ni%gy(iis)
      ni%val(ni%n) = sum(ni%val(iis:iie))
    enddo  ! iis,iie
  enddo  ! is,ie

  call logmsg('Summarized # of cells: '//str(ni%n))
  call realloc(ni%gx, ni%n, clear=.false.)
  call realloc(ni%gy, ni%n, clear=.false.)
  call realloc(ni%val, ni%n, clear=.false.)

  ni%gxs = minval(ni%gx)
  ni%gxe = maxval(ni%gx)
  ni%gys = minval(ni%gy)
  ni%gye = maxval(ni%gy)
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end subroutine aggregate_network_meshisect
!---------------------------------------------------------------
!
!---------------------------------------------------------------
logical function reached_nwk(gx, gy) result(res)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'IP__reached_nwk'
  integer, intent(in) :: gx, gy

  integer :: igx, igy, gxx, gyy
  integer :: n, i
  integer :: stat
!logical :: is_debug
!is_debug = gx == 60368 .and. gy == 37787

  res = .false.

  if( .not. is_fdr_land(fdrmap(gx,gy)) )then
    nwkmap(gx,gy) = NWKMESHREL__OCEAN
    return
  endif

  stat = NWKMESHREL__UNKNOWN
  n = 0

  igx = gx
  igy = gy
  do
!if( is_debug )then
!  call logmsg('nwk: '//str(nwkmap(igx,igy))//' fdr: '//str(fdrmap(igx,igy)))
!endif
    selectcase( nwkmap(igx,igy) )
    !-----------------------------------------------------------
    ! Case: Reaches this network
    case( NWKMESHREL__ISCT, &
          NWKMESHREL__REACH )
      res = .true.
      stat = NWKMESHREL__REACH
      exit
    !-----------------------------------------------------------
    ! Case: Not confirmed
    case( NWKMESHREL__UNKNOWN )
      if( size(lst_gx) == n )then
        call realloc(lst_gx, n*2, clear=.false.)
        call realloc(lst_gy, n*2, clear=.false.)
      endif
      call add(n)
      lst_gx(n) = igx
      lst_gy(n) = igy
    !-----------------------------------------------------------
    ! Case: Reaches other network
    case( NWKMESHREL__ISCT_OTHER, &
          NWKMESHREL__REACH_OTHER )
      stat = NWKMESHREL__REACH_OTHER
      exit
    !-----------------------------------------------------------
    ! Case: Go out of domain
    case( NWKMESHREL__OUT )
      stat = NWKMESHREL__OUT
      exit
    !-----------------------------------------------------------
    ! Case: Reaches ocean
    case( NWKMESHREL__OCEAN )
      !if( n > 0 )then
      !  call errend('nwkmap == '//str(NWKMESHREL__OCEAN)//' (ocean)'//&
      !    ' and n > 0'//&
      !    '\n(gx,gy): ('//str((/gx,gy/),',')//')')
      !endif
      stat = NWKMESHREL__OCEAN
      exit
    !-----------------------------------------------------------
    ! Case: ERROR
    case default
      call errend(ERROR_CODE__VALUE, 'nwkmap == '//str(nwkmap(igx,igy)), &
        MODNAM, PRCNAM)
    endselect
    !-----------------------------------------------------------
    ! Check if it reached outlet
    !-----------------------------------------------------------
    selectcase( fdrmap(igx,igy) )
    case( 1_1: )
      continue
    case( FDR__RIVERMOUTH, &
          FDR__INLAND )
      stat = NWKMESHREL__OUT
      exit
    case( FDR__MISS, &
          FDR__UNDEF )
      call errend(ERROR_CODE__VALUE, 'fdr == '//str(fdrmap(igx,igy))//&
      '\n  (gx,gy): '//str((/gx,gy/),','))
    case default
      call errend(ERROR_CODE__VALUE, 'fdr == '//str(fdrmap(igx,igy)))
    endselect
    !-----------------------------------------------------------
    ! Move to the next grid
    !-----------------------------------------------------------
    call get_nextxy(igx, igy, fdrmap(igx,igy), gxx, gyy)
    igx = gxx
    igy = gyy

    if( gxx < gxs_outer .or. gxx > gxe_outer .or. &
        gyy < gys_outer .or. gyy > gye_outer )then
      stat = NWKMESHREL__OUT
      exit
    endif
  enddo

  do i = 1, n
    nwkmap(lst_gx(i),lst_gy(i)) = stat
  enddo
end function reached_nwk
!---------------------------------------------------------------
end subroutine makeHiresNetworkMask__core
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
subroutine trimCatm(&
  catmType, resl, modification, &
  id, csVarNames, csOutFmts, overwrite &
)
  use c3_jflw_const, &
    jflw_set_resolution => jflw_set_resolution
  use c3_jflw_util, only: &
    jflw_get_id_range
  use c3_jflw_io, only: &
    jflw_strid, &
    jflw_get_f_lst_tile
  use c3_strnk_io, only: &
    strnk_get_f_lst_networks_mesh
  use c3_joint_data, only: &
    get_varopt
  implicit none
  character(CLEN_PATH), parameter :: PRCNAM = 'trimCatm'
  character(*), intent(in) :: catmType
  character(*), intent(in) :: resl
  integer     , intent(in) :: modification
  character(*), intent(in) :: csVarNames  ! comma-separated varNames
  character(*), intent(in) :: id
  character(*), intent(in) :: csOutFmts  ! comma-separated
  logical     , intent(in) :: overwrite

  type(container_char_), pointer :: lst_varName(:)
  type(container_char_), pointer :: lst_outFmt(:)
  character(32) :: id_
  integer :: id_int, idmin_int, idmax_int
  integer :: nCatm, jCatm
  real(8) :: area
  integer :: info

  character(CLEN_PATH) :: dir1_elv_in, dir2_elv_in, dir1_fdr_in, dir2_fdr_in, &
                          dir1_elv_out, dir2_elv_out, dir1_fdr_out, dir2_fdr_out
  character(CLEN_PATH) :: f
  integer :: un
  character :: c_

  call logbgn(PRCNAM, MODNAM)
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  call jflw_set_resolution(resl)

  call read_words(csVarNames, lst_varName)
  call read_words(csOutFmts, lst_outFmt)

  call get_varopt(&
    catmType, modification, PRCNAM, &
    dir1_elv_in , dir2_elv_in , dir1_fdr_in , dir2_fdr_in , &
    dir1_elv_out, dir2_elv_out, dir1_fdr_out, dir2_fdr_out  &
  )
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  selectcase( catmType )
  !-------------------------------------------------------------
  ! Case: J-FlwDir basin
  case( CATMTYPE__BASIN )
    if( id == '' )then
      f = jflw_get_f_lst_tile(resl, 'id_area')
      call logmsg('Reading '//dataPath(f))
      open(newunit=un, file=f, status='old')
      read(un,*) c_, nCatm
      read(un,*)
      do jCatm = 1, nCatm
        read(un,*) c_, id_, area
        if( area < BASIN_AREA_THRESH_M2 ) exit
        call core(id_)
      enddo  ! jCatm
      close(un)

    elseif( index(id, '-') /= 0 )then
      call jflw_get_id_range(id, idmin_int, idmax_int)
      do id_int = idmin_int, idmax_int
        id_ = jflw_strid(id_int)
        call logmsg('Basin '//str(id_))
        call core(id_)
      enddo

    else
      call logmsg('Basin '//str(id))
      call core(id)
    endif
  !-------------------------------------------------------------
  ! Case: StrRank network
  case( CATMTYPE__NETWORK )
    if( id == '' )then
      f = strnk_get_f_lst_networks_mesh(resl)
      call logmsg('Reading '//dataPath(f))
      open(newunit=un, file=f, status='old')
      read(un,*) c_, nCatm
      read(un,*)
      do jCatm = 1, nCatm
        read(un,*) c_, id_, info
        call logmsg('Network '//str(id_))
        if( info /= 0 )then
          call logmsg('  This network is not valid. Skipped.')
          cycle
        endif
        call core(id_)
      enddo  ! jCatm
      close(un)

    else
      call logmsg('Network '//str(id))
      call core(id)
    endif
  !-------------------------------------------------------------
  ! Case: StrRank network set
  case( CATMTYPE__NETWORKSET )
    call errend(ERROR_CODE__NOIMPLEMENTATION, 'catmType == '//str(catmType))
  !-------------------------------------------------------------
  ! Case: ERROR
  case default
    call errend(ERROR_CODE__VALUE, 'catmType == '//str(catmType))
  endselect
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
!---------------------------------------------------------------
contains
!---------------------------------------------------------------
!
!---------------------------------------------------------------
subroutine core(id)
  implicit none
  character(*), intent(in) :: id

  call trimCatm__core(&
    catmType, resl, id, lst_varName, lst_outFmt, &
    dir2_elv_in, dir2_fdr_in, dir1_elv_out, dir1_fdr_out, &
    overwrite &
  )
end subroutine core
!---------------------------------------------------------------
end subroutine trimCatm
!===============================================================
!
!===============================================================
subroutine trimCatm__core(&
  catmType, resl, id, lst_varName, lst_outFmt, &
  dir_elv_in, dir_fdr_in, dir_elv_out, dir_fdr_out, &
  overwrite &
)
  use c3_jflw_const
  use c3_jflw_io, only: &
    jflw_intId                      , &
    jflw_get_f_map_basin            , &
    jflw_read_basin_domain_from_each, &
    jflw_read_map_from_tile         , &
    jflw_read_basin_map_from_tile
  use c3_strnk_io, only: &
    strnk_get_f_network_mesh      , &
    strnk_read_network_mesh_domain
  use c3_rri_io, only: &
    rri_get_f_data, &
    rri_read_map  , &
    rri_write_map
  use c3_joint_data, only: &
    get_miss, &
    conv_fdr_jflw2rri
  implicit none
  character(CLEN_PATH), parameter :: PRCNAM = 'trimCatm__core'
  character(*), intent(in) :: catmType
  character(*), intent(in) :: resl
  character(*), intent(in) :: id
  type(container_char_), intent(in) :: lst_varName(:)
  type(container_char_), intent(in) :: lst_outFmt(:)
  character(*), intent(in) :: dir_elv_in, dir_fdr_in, dir_elv_out, dir_fdr_out
  logical     , intent(in) :: overwrite

  integer(1), allocatable :: i1map(:,:)
  integer(4), allocatable :: i4map(:,:)
  real(4)   , allocatable :: r4map(:,:)
  logical(1), allocatable :: mskmap(:,:)
  integer(1) :: i1miss
  integer(4) :: i4miss
  real(4)    :: r4miss
  integer :: nx, ny, gxs, gxe, gys, gye
  real(8) :: west, east, south, north
  character(CLEN_VAR) :: inputDataName
  character(CLEN_KEY) :: dtype
  character(CLEN_PATH) :: f_msk, f_var
  logical :: is_ok
  integer :: iVarName
  integer :: iOutFmt
  character(:), allocatable :: varName
  character(:), allocatable :: outFmt

  character(CLEN_KEY), parameter :: OUTFMT__DEFAULT = 'default'
  character(CLEN_KEY), parameter :: OUTFMT__RRI     = 'rri'

  call logbgn(PRCNAM, MODNAM, '-p')
  !-------------------------------------------------------------
  ! Check if output files exist
  !-------------------------------------------------------------
  allocate(character(1) :: varName)
  allocate(character(1) :: outFmt)

  is_ok = .true.
  do iVarName = 1, size(lst_varName)
    varName = lst_varName(iVarName)%val
    do iOutFmt = 1, size(lst_outFmt)
      outFmt = lst_outFmt(iOutFmt)%val
      f_var = get_f_var(catmType, varName, outFmt)
      if( .not. file_exists(f_var) )then
        is_ok = .false.
        exit
      endif
    enddo  ! iOutFmt
  enddo  ! iVarName

  if( .not. overwrite .and. is_ok )then
    call logmsg('All output files already exist.')
    call logret(PRCNAM, MODNAM)
    return
  endif
  !-------------------------------------------------------------
  ! Prep. mask
  !-------------------------------------------------------------
  call logent('Preparing a mask')

  selectcase( catmType )
  !-------------------------------------------------------------
  ! Case: J-FlwDir basin map
  case( CATMTYPE__BASIN )
    call jflw_read_basin_domain_from_each(&
      resl, id, &
      nx, ny, gxs, gxe, gys, gye, &
      west, east, south, north &
    )

    call logmsg('(nx,ny): ('//str((/gxe-gxs+1,gye-gys+1/),JFLW_DGT_GXY,',')//&
        ') ['//str((/gxs,gxe/),JFLW_DGT_GXY,':')//','//&
        str((/gys,gye/),JFLW_DGT_GXY,':')//']')
    call logmsg('BBox: '//sBBox(west,east,south,north))

    allocate(mskmap(gxs:gxe,gys:gye))

    allocate(i4map(gxs:gxe,gys:gye))
    call jflw_read_map_from_tile(&
      resl, 'bsn', DTYPE_INT4, JFLW_BSN_MISS, gxs, gys, &
      i4map &
    )
    where( i4map == jflw_intId(id) )
      mskmap = .true.
    elsewhere
      mskmap = .false.
    endwhere
    deallocate(i4map)
  !-------------------------------------------------------------
  ! Case: Network mesh
  case( CATMTYPE__NETWORK )
    call strnk_read_network_mesh_domain(&
      resl, id, &
      nx, ny, gxs, gxe, gys, gye, &
      west, east, south, north &
    )

    allocate(mskmap(gxs:gxe,gys:gye))

    allocate(i1map(gxs:gxe,gys:gye))

    f_msk = strnk_get_f_network_mesh(resl, 'rel', id)
    call rbin(i1map, f_msk)

    where( i1map > 0_1 )
      mskmap = .true.
    elsewhere
      mskmap = .false.
    endwhere

    deallocate(i1map)
  !-------------------------------------------------------------
  ! Case: Network set mesh
  case( CATMTYPE__NETWORKSET )
    call errend(ERROR_CODE__NOIMPLEMENTATION, 'catmType == '//str(catmType))
  !-------------------------------------------------------------
  ! Case: ERROR
  case default
    call errend(ERROR_CODE__VALUE, 'catmType == '//str(catmType))
  endselect

  call logext()
  !-------------------------------------------------------------
  ! Trim map and output
  !-------------------------------------------------------------
  call logent('Trimming')

  do iVarName = 1, size(lst_varName)
    varName = lst_varName(iVarName)%val

    do iOutfmt = 1, size(lst_outfmt)
      outFmt = lst_outFmt(iOutFmt)%val

      selectcase( outFmt )
      case( OUTFMT__DEFAULT )
        inputDataName = DATANAME__JFLW
      case( OUTFMT__RRI )
        inputDataName = DATANAME__RRI
      case default
        call errend(ERROR_CODE__VALUE, 'outFmt == '//str(outFmt))
      endselect

      selectcase( varName )
      !-----------------------------------------------------------
      ! Case: Int1 (dir, landuse)
      case( VARNAME__FDR, VARNAME__LANDUSE )
        dtype = DTYPE_INT1

        call get_miss(inputDataName, varName, i1miss)

        if( .not. allocated(i1map) ) allocate(i1map(gxs:gxe,gys:gye))

        call jflw_read_map_from_tile(&
          resl, varName, DTYPE_INT1, i1miss, gxs, gys, &
          i1map, &
          opt_var=select_dir_in(varName) &
        )

        where( .not. mskmap ) i1map = i1miss
      !-----------------------------------------------------------
      ! Case: Int4 (upg)
      case( VARNAME__UPG )
        dtype = DTYPE_INT4

        call get_miss(inputDataName, varName, i4miss)

        if( .not. allocated(i4map) ) allocate(i4map(gxs:gxe,gys:gye))

        call jflw_read_map_from_tile(&
          resl, varName, DTYPE_INT4, i4miss, gxs, gys, &
          i4map, &
          opt_var=select_dir_in(varName) &
        )

        where( .not. mskmap ) i4map = i4miss
      !-----------------------------------------------------------
      ! Case: Real (elv, upa, wth)
      case( VARNAME__ELV, VARNAME__UPA, VARNAME__WTH )
        dtype = DTYPE_REAL

        call get_miss(inputDataName, varName, r4miss)

        if( .not. allocated(r4map) ) allocate(r4map(gxs:gxe,gys:gye))

        call jflw_read_map_from_tile(&
          resl, varName, DTYPE_REAL, r4miss, gxs, gys, &
          r4map, &
          opt_var=select_dir_in(varName) &
        )

        where( .not. mskmap ) r4map = r4miss
      !-----------------------------------------------------------
      ! Case: ERROR
      case default
        call errend(ERROR_CODE__VALUE, 'varName == '//str(varName))
      endselect
      !-----------------------------------------------------------
      ! Output
      !-----------------------------------------------------------
      f_var = get_f_var(catmType, varName, outFmt)
      call mkdir(dirname(f_var))

      selectcase( outFmt )
      !---------------------------------------------------------
      ! Case: Default (plain binary)
      case( OUTFMT__DEFAULT )
        call logmsg('Writing '//dataPath(f_var))

        selectcase( dtype )
        case( DTYPE_INT1 )
          call wbin(i1map, f_var, replace=.true.)
        case( DTYPE_INT4 )
          call wbin(i4map, f_var, replace=.true.)
        case( DTYPE_REAL )
          call wbin(r4map, f_var, replace=.true.)
        case default
          call errend(ERROR_CODE__VALUE, 'dtype == '//str(dtype))
        endselect
      !---------------------------------------------------------
      ! Case: RRI
      case( OUTFMT__RRI )
        if( varName == VARNAME__FDR )then
          if( .not. allocated(i4map) ) allocate(i4map(gxs:gxe,gys:gye))
          call conv_fdr_jflw2rri(i1map, i4map)
          i4miss = int(i1miss,4)
          dtype = DTYPE_INT4
        endif

        selectcase( dtype )
        case( DTYPE_INT1 )
          call rri_write_map(&
            catmType, resl, varName, id, &
            i1map, i1miss, &
            west, south, JFLW_GRIDSIZE_LON &
          )
        case( DTYPE_INT4 )
          call rri_write_map(&
            catmType, resl, varName, id, &
            i4map, i4miss, &
            west, south, JFLW_GRIDSIZE_LON &
          )
        case( DTYPE_REAL )
          call rri_write_map(&
            catmType, resl, varName, id, &
            r4map, r4miss, &
            west, south, JFLW_GRIDSIZE_LON &
          )
        case default
          call errend(ERROR_CODE__VALUE, 'dtype == '//str(dtype))
        endselect
      !---------------------------------------------------------
      ! Case: ERROR
      case default
        call errend(ERROR_CODE__VALUE, 'outFmt == '//str(outFmt))
      endselect
    enddo  ! iOutfmt
  enddo  ! iVar

  call logext()
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  if( allocated(i1map) ) deallocate(i1map)
  if( allocated(i4map) ) deallocate(i4map)
  if( allocated(r4map) ) deallocate(r4map)
  if( allocated(mskmap) ) deallocate(mskmap)
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
!---------------------------------------------------------------
contains
!---------------------------------------------------------------
!
!---------------------------------------------------------------
function select_dir_in(varName) result(res)
  implicit none
  character(*), intent(in) :: varName
  character(:), allocatable :: res

  allocate(character(1) :: res)

  selectcase( varName )
  case( VARNAME__FDR, VARNAME__UPG, VARNAME__UPA )
    res = dir_fdr_in
  case( VARNAME__ELV )
    res = dir_elv_in
  case default
    res = ''
  endselect
end function select_dir_in
!---------------------------------------------------------------
function select_dir_out(varName) result(res)
  implicit none
  character(*), intent(in) :: varName
  character(:), allocatable :: res

  allocate(character(1) :: res)

  selectcase( varName )
  case( VARNAME__FDR, VARNAME__UPG, VARNAME__UPA )
    res = dir_fdr_out
  case( VARNAME__ELV )
    res = dir_elv_out
  case default
    res = ''
  endselect
end function select_dir_out
!---------------------------------------------------------------
!
!---------------------------------------------------------------
character(CLEN_PATH) function get_f_var(&
  catmType, varName, outFmt &
) result(f)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'IP__get_f_var'
  character(*), intent(in) :: catmType
  character(*), intent(in) :: varName
  character(*), intent(in) :: outFmt

  call logbgn(PRCNAM, MODNAM, '-p')
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  selectcase( outFmt )
  case( OUTFMT__DEFAULT )
    selectcase( catmType )
    case( CATMTYPE__BASIN )
      f = jflw_get_f_map_basin(resl, varName, id, dir=select_dir_out(varName))
    case( CATMTYPE__NETWORK )
      f = strnk_get_f_network_mesh(resl, varName, id, dir=select_dir_out(varName))
    case( CATMTYPE__NETWORKSET )
      call errend(ERROR_CODE__NOIMPLEMENTATION, 'catmType == '//str(catmType))
    case default
      call errend(ERROR_CODE__VALUE, 'catmType == '//str(catmType))
    endselect
  case( OUTFMT__RRI )
    f = rri_get_f_data(catmType, resl, varName, id, dir=select_dir_out(varName))
  case default
    call errend(ERROR_CODE__VALUE, 'outFmt == '//str(outFmt))
  endselect
  !-------------------------------------------------------------
  call logret()
end function get_f_var
!---------------------------------------------------------------
end subroutine trimCatm__core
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
subroutine copy_network_cmn2local(cmnnwk, nwk)
  implicit none
  type(cmn_network_), intent(in) :: cmnnwk
  type(network_), intent(inout) :: nwk

  type(cmn_channel_), pointer :: cmnch
  type(channel_), pointer :: ch
  integer :: jCh

  allocate(character(1) :: nwk%id)
  nwk%id = cmnnwk%id

  nwk%nCh = cmnnwk%nCh
  allocate(nwk%channel(nwk%nCh))
  do jCh = 1, nwk%nCh
    ch => nwk%channel(jCh)
    cmnch => cmnnwk%channel_(jCh)

    ch%n = cmnch%n
    allocate(ch%lon(ch%n))
    allocate(ch%lat(ch%n))
    ch%lon(:) = cmnch%lon(:)
    ch%lat(:) = cmnch%lat(:)

    allocate(ch%node(2))
    ch%node(:)%lon = cmnch%node_(:)%lon
    ch%node(:)%lat = cmnch%node_(:)%lat
  enddo  ! jCh
end subroutine copy_network_cmn2local
!===============================================================
!
!===============================================================
subroutine copy_meshisct_cmn2local(cmnnwk, nwk)
  implicit none
  type(cmn_network_), intent(in) :: cmnnwk
  type(network_), intent(inout) :: nwk

  type(cmn_meshisct_), pointer :: cmnisct
  type(meshisct_), pointer :: isct

  integer :: jCh

  if( .not. allocated(nwk%id) )then
    allocate(character(1) :: nwk%id)
    nwk%id = cmnnwk%id
  endif

  if( nwk%nCh == 0 )then
    nwk%nCh = cmnnwk%nCh
    allocate(nwk%channel(nwk%nCh))
  else
    if( nwk%nCh /= cmnnwk%nCh )then
      call errend(ERROR_CODE__CONDITION, 'nwk%nCh /= cmnnwk%nCh')
    endif

    if( associated(nwk%channel) )then
      if( size(nwk%channel) /= nwk%nCh )then
        call errend(ERROR_CODE__CONDITION, 'size(nwk%channel) /= nwk%nCh')
      endif
    else
      allocate(nwk%channel(nwk%nCh))
    endif
  endif

  do jCh = 1, nwk%nCh
    isct => nwk%channel(jCh)%meshisct
    cmnisct => cmnnwk%channel_(jCh)%meshisct_

    isct%n = cmnisct%n
    allocate(isct%gx(isct%n))
    allocate(isct%gy(isct%n))
    allocate(isct%val(isct%n))
    isct%gx(:) = cmnisct%gx(:)
    isct%gy(:) = cmnisct%gy(:)
    isct%val(:) = cmnisct%val(:)
  enddo  ! jCh
end subroutine copy_meshisct_cmn2local
!===============================================================
!
!===============================================================
subroutine copy_meshisct_local2cmn(nwk, cmnnwk)
  implicit none
  type(network_), intent(in) :: nwk
  type(cmn_network_), intent(inout) :: cmnnwk

  type(cmn_meshisct_), pointer :: cmnisct
  type(meshisct_), pointer :: isct

  integer :: jCh

  if( .not. allocated(cmnnwk%id) )then
    allocate(character(1) :: cmnnwk%id)
    cmnnwk%id = nwk%id
  endif

  if( cmnnwk%nCh == 0 )then
    cmnnwk%nCh = nwk%nCh
    allocate(cmnnwk%channel_(cmnnwk%nCh))
  endif

  do jCh = 1, cmnnwk%nCh
    cmnisct => cmnnwk%channel_(jCh)%meshisct_
    isct => nwk%channel(jCh)%meshisct

    cmnisct%n = isct%n
    allocate(cmnisct%gx(cmnisct%n))
    allocate(cmnisct%gy(cmnisct%n))
    allocate(cmnisct%val(cmnisct%n))
    cmnisct%gx(:) = isct%gx(:)
    cmnisct%gy(:) = isct%gy(:)
    cmnisct%val(:) = isct%val(:)
  enddo  ! jCh
end subroutine copy_meshisct_local2cmn
!===============================================================
!
!===============================================================
end module mod_mesh
