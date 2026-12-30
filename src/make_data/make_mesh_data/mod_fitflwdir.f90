module mod_fitflwdir
  use lib_const
  use lib_base
  use lib_log
  use lib_util
  use lib_array
  use lib_math
  use lib_io
  use c1_const
  use c1_util
  use c2_strnk_const, only: &
    DGT_NWKID
  use c2_strnk_type, only: &
    cmn_node_, &
    cmn_meshisct_, &
    cmn_channel_, &
    cmn_watsys_, &
    cmn_nwknode_, &
    cmn_network_
  use c3_joint_const
  implicit none
  private
  !-------------------------------------------------------------
  ! Public procedures
  !-------------------------------------------------------------
  public :: fitFlwDirToNetwork
  !-------------------------------------------------------------
  ! Private module variables
  !-------------------------------------------------------------
  type, extends(cmn_node_) :: node_
    logical :: is_outlet
  end type

  type, extends(cmn_meshisct_) :: meshisct_
  end type

  type, extends(cmn_channel_) :: channel_
    type(node_), pointer :: node(:)
    real(8) :: west, east, south, north
    type(meshisct_) :: meshisct
    type(meshisct_) :: meshisct_core
    logical :: is_main
  end type

  type, extends(cmn_nwknode_) :: nwknode_
  end type

  type :: network_
    character(DGT_NWKID) :: id
    integer :: nCh
    type(channel_), pointer :: channel(:)
    integer :: nNode
    type(nwknode_), pointer :: node(:)
    integer :: nx, ny
    integer :: gxs, gxe, gys, gye
    real(8) :: west, east, south, north
    integer, pointer :: jCh(:)
  end type
  !-------------------------------------------------------------
  ! Private module variables
  !-------------------------------------------------------------
  character(CLEN_PROC), parameter :: MODNAM = 'mod_fitflwdir'
  !-------------------------------------------------------------
contains
!===============================================================
!
!===============================================================
subroutine fitFlwDirToNetwork(&
  networkType, resl, modification, id, &
  overwrite &
)
  use c3_strnk_io, only: &
    strnk_get_f_lst_networks_channel
  use c3_jflw_const
  use c3_joint_data, only: &
    get_varopt
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'fitFlwDirToNetwork'
  character(*), intent(in) :: networkType
  character(*), intent(in) :: resl
  integer     , intent(in) :: modification
  character(*), intent(in) :: id
  logical     , intent(in) :: overwrite

  character(DGT_NWKID) :: id_
  integer :: nBasin, iBasin

  character(CLEN_PATH) :: dir1_elv_in, dir2_elv_in, dir1_fdr_in, dir2_fdr_in, &
                          dir1_elv_out, dir2_elv_out, dir1_fdr_out, dir2_fdr_out
  character(CLEN_PATH) :: f
  integer :: un
  character :: c_

  call logbgn(PRCNAM, MODNAM)
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  call get_varopt(&
    networkType, modification, PRCNAM, &
    dir1_elv_in , dir2_elv_in , dir1_fdr_in , dir2_fdr_in , &
    dir1_elv_out, dir2_elv_out, dir1_fdr_out, dir2_fdr_out  &
  )

  call jflw_set_resolution(resl)
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  selectcase( networkType )
  !-------------------------------------------------------------
  ! Case: network
  case( NETWORKTYPE__NETWORK )

    if( id == '' )then
      f = strnk_get_f_lst_networks_channel()
      call logmsg('Reading '//dataPath(f))
      open(newunit=un, file=f, status='old')
      read(un,*) c_, nBasin
      read(un,*)
      do iBasin = 1, nBasin
        read(un,*) c_, id_
        call logmsg('Network '//str(id_))
        call core(id_)
      enddo  ! iBasin/
      close(un)
    else
      call logmsg('Network '//str(id))
      call core(id)
    endif
  !-------------------------------------------------------------
  ! Case: networkset
  case( NETWORKTYPE__NETWORKSET )

    call errend(ERROR_CODE__NOIMPLEMENTATION, 'networkType == '//str(networkType))

  !-------------------------------------------------------------
  ! Case: ERROR
  case default
    call errend(ERROR_CODE__VALUE, 'networkType == '//str(networkType))
  endselect
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
!---------------------------------------------------------------
contains
!---------------------------------------------------------------
subroutine core(id)
  implicit none
  character(*), intent(in) :: id

  call fitFlwDirToNetwork__network(&
    resl, id, &
    dir1_elv_in , dir2_elv_in , dir1_fdr_in , dir2_fdr_in , &
    dir1_elv_out, dir2_elv_out, dir1_fdr_out, dir2_fdr_out, &
    overwrite &
  )
end subroutine core
!---------------------------------------------------------------
end subroutine fitFlwDirToNetwork
!===============================================================
!
!===============================================================
subroutine fitFlwDirToNetwork__network(&
  resl, id, &
  dir1_elv_in , dir2_elv_in , dir1_fdr_in , dir2_fdr_in , &
  dir1_elv_out, dir2_elv_out, dir1_fdr_out, dir2_fdr_out, &
  overwrite &
)
  use c2_jflw_const
  use c2_jflw_grid, only: &
    center_of_gx , &
    center_of_gy , &
    north_of_gy  , &
    south_of_gy  , &
    get_nextxy   , &
    get_fdr      , &
    get_angle_fdr, &
    all_sources_reach_outlet
  use c2_jflw_io, only: &
    read_map_from_tile
  use c2_strnk_const
  use c2_strnk_io, only: &
    read_network            , &
    read_network_mesh_domain, &
    get_f_network_channel   , &
    get_f_network_meshisct  , &
    get_f_network_mesh    
  use c2_strnk_util, only: &
    clear_cmn_network
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'fitFlwDirToNetwork__network'
  character(*), intent(in) :: resl
  character(*), intent(in) :: id
  character(*), intent(in) :: dir1_elv_in , dir2_elv_in , dir1_fdr_in , dir2_fdr_in , &
                              dir1_elv_out, dir2_elv_out, dir1_fdr_out, dir2_fdr_out
  logical     , intent(in) :: overwrite

  type(network_) :: nwk
  type(channel_), pointer :: ch
  type(meshisct_), pointer :: ci
  type(meshisct_), pointer :: cc
  type(nwknode_), pointer :: nwknode
  type(cmn_network_) :: cmnnwk
  integer(1), allocatable :: isc(:,:)  !(gxs:gxe,gys:gye)
  integer(1), allocatable :: fdr(:,:)  !(gxs:gxe,gys:gye)
  real(4)   , allocatable :: upa(:,:)  !(gxs:gxe,gys:gye)
  integer(1), allocatable :: reach(:,:)
  logical(1), allocatable :: passed(:,:)
  real(8)   , allocatable :: elv(:,:)
  real(8)   , allocatable :: tmpr8(:,:)
  integer, allocatable :: lst_iNode_src(:)  !(nNode_src)
  real(8), allocatable :: lst_dist_src(:)
  real(8), pointer :: mesh_size(:)  !(gys:gye)
  integer, pointer :: lst_gx(:), lst_gy(:)  !(nMesh)
  integer, pointer :: lst_gx_tmp(:), lst_gy_tmp(:)  !(nMesh)
  real(8), pointer :: lst_leng(:)
  logical, pointer :: lst_counted(:)
  real(8) :: leng_mesh
  integer :: nNode_src
  integer :: jCh
  integer :: is, ie
  integer :: iNode, iiNode
  integer :: nMesh, iMesh, jMesh
  logical :: is_ok
  integer :: gx, gy, gxx, gyy, gxs, gxe, gys, gye, &
             igx, igy, jgx, jgy, kgx, kgy
  integer :: n, i
  real(8) :: upa_max
  real(8), pointer :: lst_lon(:), lst_lat(:)
  integer, pointer :: lst_jCh(:), lst_jNode(:)
  integer, pointer :: arg(:)
  integer :: stat

  integer :: iter
  integer :: info

  character(CLEN_PATH) :: f, f_report, f_error
  integer :: un, un_report
  character(:), allocatable :: msg

  integer, parameter :: THRESH_ITER = 10000

  integer(1), parameter :: REACH__RIVERMOUTH = 1  ! Reaches river mouth
  integer(1), parameter :: REACH__INLAND     = 2  ! Reaches inland mouth
  integer(1), parameter :: REACH__OCEAN      = 3  ! Finally directly flows into ocean
  integer(1), parameter :: REACH__SOURCE     = -1  ! Used for marking source grids
  integer(1), parameter :: REACH__MISS       = -2  ! Ocean grid
  integer(1), parameter :: REACH__UNDEF      = -99  ! Undefined

  logical :: debug_this = .false.
!  integer :: jCh_debug = 8992
!  integer :: gx1, gy1, gx2, gy2

!  gx1 = 63567; gy1 = 35885
!  gx2 = 63568; gy2 = 35885

  call logbgn(PRCNAM, MODNAM, '-p')
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  allocate(character(1) :: msg)

  if( .not. overwrite .and. &
      file_exists(get_f_network_mesh(resl, 'dir', id, &
                    dir=dir1_fdr_out, opt_var=dir2_fdr_out)) )then
    call logmsg('Output file already exists.')
    call logret(PRCNAM, MODNAM)
    return
  endif

  nullify(lst_gx, lst_gy)
  nullify(lst_leng)
  nullify(lst_counted)
  nullify(lst_lon, lst_lat)
  nullify(lst_jCh, lst_jNode)
  nullify(arg)

  f_report = get_f_network_mesh(resl, 'report', id, &
    dir=dir1_fdr_out, opt_var=dir2_fdr_out)
  call mkdir(dirname(f_report))
  open(newunit=un_report, file=f_report, status='replace')
  !-------------------------------------------------------------
  ! Read input data
  !-------------------------------------------------------------
  call logent('Loading input data')

  ! Channels
  allocate(character(1) :: cmnnwk%id)
  cmnnwk%id = trim(id)

  call read_network(cmnnwk, info)
  if( info /= 0 )then
    call clear_cmn_network(cmnnwk)
    call logret(PRCNAM, MODNAM)
    return
  endif

  call copy_cmnnwk(cmnnwk, nwk)

  call clear_cmn_network(cmnnwk)

  ! Mesh domain
  call read_network_mesh_domain(&
    resl, id, &
    nwk%nx, nwk%ny, nwk%gxs, nwk%gxe, nwk%gys, nwk%gye, &
    nwk%west, nwk%east, nwk%south, nwk%north, &
    echo=.true. &
  )

  call logmsg('Mesh: ('//str((/nwk%nx,nwk%ny/),',')//') '//&
                    '['//str((/nwk%gxs,nwk%gxe/),DGT_GXY,':')//&
                    ','//str((/nwk%gys,nwk%gye/),DGT_GXY,':')//']')

  ! Intersections
  f = get_f_network_meshisct(MESHTYPE__JFLW, resl, id)
  call logmsg('Reading '//dataPath(f))

  open(newunit=un, file=f, form='unformatted', access='sequential', status='old')
  read(un)  ! nCh
  do jCh = 1, nwk%nCh
    ch => nwk%channel(jCh)
    ci => ch%meshisct

    read(un) ci%n
    allocate(ci%gx(ci%n))
    allocate(ci%gy(ci%n))
    allocate(ci%val(ci%n))
    read(un) ci%gx(:)  ! sorted
    read(un) ci%gy(:)
    read(un) ci%val(:)

    ci%gxs = minval(ci%gx)
    ci%gxe = maxval(ci%gx)
    ci%gys = minval(ci%gy)
    ci%gye = maxval(ci%gy)

!if( any(ci%gx == gx1 .and. ci%gy == gy1) )then
!  call logmsg('ch '//str(jCh)//' intersects ('//str((/gx1,gy1/),',')//')')
!endif
!if( any(ci%gx == gx2 .and. ci%gy == gy2) )then
!  call logmsg('ch '//str(jCh)//' intersects ('//str((/gx2,gy2/),',')//')')
!endif 
  enddo  ! jCh
  close(un)
!stop

  if( nwk%gxs > minval(nwk%channel(:)%meshisct%gxs) .or. &
      nwk%gxe < maxval(nwk%channel(:)%meshisct%gxe) .or. &
      nwk%gys > minval(nwk%channel(:)%meshisct%gys) .or. &
      nwk%gye < maxval(nwk%channel(:)%meshisct%gye) )then
    call errend(ERROR_CODE__CONDITION, &
      'Inconsistency between domain and intersection.'//&
    '\nintersection: ['//&
       str((/minval(nwk%channel(:)%meshisct%gxs),&
             maxval(nwk%channel(:)%meshisct%gxe)/),DGT_GXY,':')//','//&
       str((/minval(nwk%channel(:)%meshisct%gys),&
             maxval(nwk%channel(:)%meshisct%gye)/),DGT_GXY,':')//']')
  endif

  ! Mesh data
  allocate(fdr(nwk%gxs:nwk%gxe,nwk%gys:nwk%gye))
  allocate(upa(nwk%gxs:nwk%gxe,nwk%gys:nwk%gye))
  allocate(elv(nwk%gxs:nwk%gxe,nwk%gys:nwk%gye))

  f = get_f_network_mesh(resl, 'dir', id, dir=dir1_fdr_in, opt_var=dir2_fdr_in)
  call logmsg('Reading '//dataPath(f))
  call rbin(fdr, f)

  call read_map_from_tile(&
    resl, 'upa', DTYPE_REAL, UPA_MISS, nwk%gxs, nwk%gys, &
    upa, echo=.true. &
  )

  f = get_f_network_mesh(resl, 'elv', id, dir=dir1_elv_in, opt_var=dir2_elv_in)
  call logmsg('Reading '//dataPath(f))
  call rbin(elv, f, dtype=DTYPE_REAL)

  call logmsg('Num. of river mouth : '//str(count(fdr==FDR__RIVERMOUTH))//&
            '\n        inland mouth: '//str(count(fdr==FDR__INLAND)))

  call logext()
  !-------------------------------------------------------------
  ! Find source / outlet nodes
  !-------------------------------------------------------------
  call logent('Searching for source / outlet nodes')

  nNode_src = 0
  allocate(lst_iNode_src(nwk%nNode))
  allocate(lst_dist_src(nwk%nNode))

  do iNode = 1, nwk%nNode
    nwknode => nwk%node(iNode)

    selectcase( nwknode%typ )
    case( NODETYPE_NEW__SRC )
      call add(nNode_src)
      lst_iNode_src(nNode_src) = iNode
      lst_dist_src(nNode_src) = nwknode%downleng
    case( NODETYPE_NEW__OUT, &
          NODETYPE_NEW__INTER )
      continue
    case default
      call errend(ERROR_CODE__VALUE, &
        'nwknode%typ == '//str(nwknode%typ))
    endselect
  enddo  ! iNode/

  call logmsg('Sources: '//str(nNode_src))

  allocate(arg(nNode_src))
  call argsort(lst_dist_src(:nNode_src), arg)
  call sort(lst_iNode_src(:nNode_src), arg)
  call sort(lst_dist_src(:nNode_src), arg)
  if( .not. all(lst_dist_src(2:nNode_src) >= lst_dist_src(:nNode_src-1)) )then
    call errend(ERROR_CODE__CONDITION, 'Sorting failed')
  endif
  deallocate(arg)

  call logext()
  !-------------------------------------------------------------
  ! Find channels on the route from source to outlet
  !-------------------------------------------------------------
  call logent('Searching for channels on the route from source to outlet')

  nwk%channel(:)%is_main = .false.
  do iiNode = 1, nNode_src
    iNode = lst_iNode_src(iiNode)
    nwknode => nwk%node(iNode)
    do while( nwknode%downleng > 0.d0 )
      nwk%channel(nwknode%jCh_down)%is_main = .true.
      nwknode => nwk%node(nwknode%iNode_down)
    enddo  ! while nwknode%downleng > 0
  enddo  ! iiNode

  call logmsg('Channels on the route: '//str(count(nwk%channel(:)%is_main))//' / '//str(nwk%nCh))

!if( jCh_debug > 0 )then
!  ch => nwk%channel(jCh_debug)
!  call logmsg('ch '//str(jCh_debug)//' is_main? '//str(ch%is_main))
!endif

  call logext()
  !-------------------------------------------------------------
  ! Calc. mesh size
  !-------------------------------------------------------------
  call logent('Calculating mesh size')

  allocate(mesh_size(nwk%gys:nwk%gye))

  do igy = nwk%gys, nwk%gye
    ! length in longit: dlon * R*cos(lat)
    !           latit : dlat * R
    mesh_size(igy) = sqrt(&
      (GRIDSIZE_LON*d2r * cos(center_of_gy(igy)*d2r)) &
      * (GRIDSIZE_LAT*d2r) &
    ) * EARTH_R
  enddo  ! iy/
  call logmsg('Mesh size: '//str(sum(mesh_size)/(nwk%gye-nwk%gys+1))//' [m]')

  call logext()
  !-------------------------------------------------------------
  ! Make flwdir from source to outlet
  !-------------------------------------------------------------
  call logent('Making flwdir paths from source to outlet')

  nMesh = (nwk%gxe-nwk%gxs+1) + (nwk%gye-nwk%gys+1)
  allocate(lst_gx(nMesh))
  allocate(lst_gy(nMesh))
  allocate(lst_leng(nMesh))
  allocate(lst_counted(nMesh))
  allocate(lst_gx_tmp(nMesh))
  allocate(lst_gy_tmp(nMesh))

  ! Init. intersection map
  allocate(isc(nwk%gxs:nwk%gxe,nwk%gys:nwk%gye))
  isc(:,:) = MESHISCT__NONE

  do jCh = 1, nwk%nCh
    ch => nwk%channel(jCh)
    if( ch%is_main ) cycle
    ci => ch%meshisct
    do i = 1, ci%n
      isc(ci%gx(i),ci%gy(i)) = MESHISCT__BIF_NBR
    enddo
  enddo  ! jCh

  do jCh = 1, nwk%nCh
    ch => nwk%channel(jCh)
    if( .not. ch%is_main ) cycle
    ci => ch%meshisct
    do i = 1, ci%n
      isc(ci%gx(i),ci%gy(i)) = MESHISCT__MAIN_NBR
    enddo
  enddo  ! jCh

  do iiNode = 1, nNode_src
    iNode = lst_iNode_src(iiNode)
    nwknode => nwk%node(iNode)
    !call logmsg('source#'//str(iiNode)//' node#'//str(iNode))

    debug_this = iNode == 10153
    if( debug_this )then
      call logmsg('src node#'//str(iNode,dgt(nwk%nNode))//' dist '//str(nwknode%downleng))
    endif
    !-----------------------------------------------------------
    ! Rasterize the channels
    !-----------------------------------------------------------
    call logent('Rasterize channels', opt='-p -x2')

    nMesh = 0
    iter = 0
    do while( nwknode%downleng > 0.d0 )
      call add(iter)
      if( iter > THRESH_ITER )then
        call errend(ERROR_CODE__CONDITION, 'iter > thresh')
      endif

      !if( nwknode%jCh_down == jCh_debug )then
      !  call logmsg('jCh: '//str(jCh_debug)//' iNode: '//str(iNode))
      !  !stop
      !endif

      ch => nwk%channel(nwknode%jCh_down)
      ci => ch%meshisct

      if( ch%node(2)%iNode /= nwknode%iNode_down )then
        call errend(ERROR_CODE__CONDITION, 'negative chdir')
      endif

      !if( debug_this )then
      !  nwknode2 => nwk%node(nwknode%iNode_down)
      !  call logmsg('ch#'//str(nwknode%jCh_down,dgt(nwk%nCh))//&
      !    ' '//slonlat(nwknode%lon,nwknode%lat)//&
      !    ' - '//str(slonlat(nwknode2%lon,nwknode2%lat))//&
      !    ' dist: '//str(nwk%node(nwknode2%iNode)%downleng)//&
      !    '\n['//str((/ci%gx(1),ci%gy(1)/),DGT_GXY,',')//'] - ['//&
      !    str((/ci%gx(ci%n),ci%gy(ci%n)/),DGT_GXY,',')//']'//&
      !    ' n: '//str(ci%n))
      !endif

      call update_list_isct(nMesh, lst_gx, lst_gy, lst_leng, ci)

      !iNode = nwknode%iNode_to_outlet
      !nwknode => nwk%node(nwknode%iNode_to_outlet)
      nwknode => nwk%node(nwknode%iNode_down)
      !call logmsg('  - node#'//str(iNode,dgt(nwk%nNode))//' dist '//str(nwknode%downleng))
    enddo  ! while nwknode%downleng > 0

!if( debug_this )then
!  call logmsg('before aggregation ('//str((/gx1,gy1/),',')//'): '//&
!    str(any(lst_gx(:nMesh) == gx1 .and. lst_gy(:nMesh) == gy1)))
!  call logmsg('before aggregation ('//str((/gx2,gy2/),',')//'): '//&
!    str(any(lst_gx(:nMesh) == gx2 .and. lst_gy(:nMesh) == gy2)))
!endif

    call make_continuous_mesh_line(&
      nMesh, lst_gx, lst_gy, lst_leng, mesh_size, &
      debug_this &
    )

    call logext()
    !-----------------------------------------------------------
    ! Modify flwdir
    ! 海に到達した時点でそのグリッドを河口とし、それ以降の
    ! グリッドは海洋グリッドとする
    !-----------------------------------------------------------
    call logent('Modifying flwdir', opt='-p -x2')

    iMesh = 0
    do while( iMesh < nMesh )
      call add(iMesh)
      gx = lst_gx(iMesh)
      gy = lst_gy(iMesh)
      !---------------------------------------------------------
      ! Intermediate point
      !---------------------------------------------------------
      if( iMesh < nMesh )then
        gxx = lst_gx(iMesh+1)
        gyy = lst_gy(iMesh+1)
        if( gx == gxx .and. gy == gyy )then
        endif

        if( fdr(gxx,gyy) == FDR__MISS )then
          fdr(gx,gy) = FDR__RIVERMOUTH
          exit
        else
          fdr(gx,gy) = get_fdr(gx, gy, gxx, gyy)
        endif
      !---------------------------------------------------------
      ! End point
      !---------------------------------------------------------
      else
        selectcase( fdr(gx,gy) )
        !-------------------------------------------------------
        ! Case: Normal land
        !-------------------------------------------------------
        case( 1_1: )
          ! ocean grid around -> river mouth
          if( any(fdr(max(gx-1,nwk%gxs):min(gx+1,nwk%gxe),&
                      max(gy-1,nwk%gys):min(gy+1,nwk%gye)) == FDR__MISS) )then
            fdr(gx,gy) = FDR__RIVERMOUTH

          ! river mouth around -> river mouth
          elseif( any(fdr(max(gx-1,nwk%gxs):min(gx+1,nwk%gxe),&
                          max(gy-1,nwk%gys):min(gy+1,nwk%gye)) == FDR__RIVERMOUTH) )then
            fdr(gx,gy) = FDR__RIVERMOUTH

          ! inland mouth around -> inland mouth
          elseif( any(fdr(max(gx-1,nwk%gxs):min(gx+1,nwk%gxe),&
                          max(gy-1,nwk%gys):min(gy+1,nwk%gye)) == FDR__INLAND) )then
            fdr(gx,gy) = FDR__INLAND

          ! no ocean, no outlet -> inland mouth
          else
            fdr(gx,gy) = FDR__INLAND
          endif

          exit
        !-------------------------------------------------------
        ! Case: Outlet
        ! - Not update fdr
        !-------------------------------------------------------
        case( FDR__RIVERMOUTH, FDR__INLAND )
          exit

        case( FDR__MISS )
          call errend(ERROR_CODE__VALUE, 'fdr == MISS'//&
            '\nMISS should have been trapped in upper grids.')

        case( FDR__UNDEF )
          call errend(ERROR_CODE__VALUE, 'fdr == UNDEF')

        case default
          call errend(ERROR_CODE__VALUE, 'fdr == '//str(fdr(gx,gy)))
        endselect
      !---------------------------------------------------------
      endif
    enddo  ! while iMesh < nMesh

    nMesh = iMesh

    call logext()
    !-----------------------------------------------------------
    ! Store info. of rasterized channel
    !-----------------------------------------------------------
    call logent('Storing info. of rasterized channel', opt='-p -x2')

    call realloc(lst_gx_tmp, max(nMesh, size(lst_gx_tmp)), clear=.true.)
    call realloc(lst_gy_tmp, max(nMesh, size(lst_gy_tmp)), clear=.true.)
    lst_gx_tmp(:nMesh) = lst_gx(:nMesh)
    lst_gy_tmp(:nMesh) = lst_gy(:nMesh)
    call sort2(lst_gx_tmp(:nMesh), lst_gy_tmp(:nMesh))

    nwknode => nwk%node(iNode)
    do while( nwknode%downleng > 0.d0 )
      ch => nwk%channel(nwknode%jCh_down)
!debug_this = nwknode%jCh_down == jCh_debug
      ci => ch%meshisct
      cc => ch%meshisct_core
      allocate(cc%gx(ci%n))
      allocate(cc%gy(ci%n))
      allocate(cc%val(ci%n))

      cc%n = 0
      jMesh = 1
      iMesh = 1
      do iMesh = 1, ci%n
        call search2(ci%gx(iMesh), ci%gy(iMesh), &
                     lst_gx_tmp(:nMesh), lst_gy_tmp(:nMesh), is, ie, stat)
        if( stat /= 0 ) cycle
        if( lst_gx_tmp(is) == ci%gx(iMesh) .and. lst_gy_tmp(is) == ci%gy(iMesh) )then
          call add(cc%n)
          cc%gx(cc%n) = ci%gx(iMesh)
          cc%gy(cc%n) = ci%gy(iMesh)
          cc%val(cc%n) = ci%val(iMesh)
        endif
      enddo

!if( debug_this )then
!  call logmsg('ci%n: '//str(ci%n)//' cc%n: '//str(cc%n))
!endif

      nwknode => nwk%node(nwknode%iNode_down)
    enddo  ! while nwknode%downleng > 0

    call logext()
    !-----------------------------------------------------------
    ! Calc. length of rasterized channel
    !-----------------------------------------------------------
    call logent('Calculating lengths of rasterized channels', opt='-p -x2')

    leng_mesh = 0.d0
    do jMesh = 1, nMesh
      call add(leng_mesh, mesh_size(lst_gy(iMesh)))
    enddo  ! jMesh/

    !call logmsg('leng channel: '//str(nwk%node(lst_iNode_src(iiNode))%downleng)//&
    !            ' isct: '//str(sum(lst_leng(:nMesh)))//&
    !            ' mesh: '//str(leng_mesh))

    do iMesh = 1, nMesh
      isc(lst_gx(iMesh),lst_gy(iMesh)) = MESHISCT__MAIN_ROUTE
    enddo

    call logext()
    !-----------------------------------------------------------
  enddo  ! iiNode

  deallocate(lst_iNode_src)
  deallocate(lst_dist_src)

!call logmsg('fdr('//str((/gx1,gy1/),',')//'): '//str(fdr(gx1,gy1)))
!call logmsg('fdr('//str((/gx2,gy2/),',')//'): '//str(fdr(gx2,gy2)))
  call logmsg('Num. of river mouth : '//str(count(fdr==FDR__RIVERMOUTH))//&
            '\n        inland mouth: '//str(count(fdr==FDR__INLAND)))

  call logext()
  !-------------------------------------------------------------
  ! Make a mask of grids that reach ocean
  !-------------------------------------------------------------
  call logent('Making a mask of grids that reach ocean')

  allocate(reach(nwk%gxs:nwk%gxe,nwk%gys:nwk%gye))

  ! Find source grids
  !-------------------------------------------------------------
  call logent('Finding source grids')

  reach(:,:) = REACH__SOURCE
  do igy = nwk%gys, nwk%gye
  do igx = nwk%gxs, nwk%gxe
    if( fdr(igx,igy) == FDR__MISS )then
      reach(igx,igy) = REACH__UNDEF
    elseif( fdr(igx,igy) > 0_1 )then
      call get_nextxy(igx, igy, fdr(igx,igy), gxx, gyy)
      reach(gxx,gyy) = REACH__UNDEF
    endif
  enddo  ! igx
  enddo  ! igy

  call logext()

  ! Mask grids that does not reach oceans
  !-------------------------------------------------------------
  call logent('Making a mask')

  do igy = nwk%gys, nwk%gye
  do igx = nwk%gxs, nwk%gxe
    selectcase( fdr(igx,igy) )
    case( FDR__MISS )
      reach(igx,igy) = REACH__MISS
    case( FDR__RIVERMOUTH )
      reach(igx,igy) = REACH__RIVERMOUTH
    case( FDR__INLAND )
      reach(igx,igy) = REACH__INLAND
    endselect
  enddo  ! igx
  enddo  ! igy

  allocate(passed(nwk%gxs:nwk%gxe,nwk%gys:nwk%gye))
  passed = .false.

  n = nwk%nx + nwk%ny
  call realloc(lst_gx, n, clear=.true.)
  call realloc(lst_gy, n, clear=.true.)

  do igy = nwk%gys, nwk%gye
  do igx = nwk%gxs, nwk%gxe
    if( reach(igx,igy) /= REACH__SOURCE ) cycle

    !call logmsg('source('//str((/igx,igy/),DGT_GXY,',')//')')
    !-----------------------------------------------------------
    ! Judge the type of the destination
    !-----------------------------------------------------------
    call logent('Judging the type of the destination', opt='-p')

    gx = igx
    gy = igy
    is_ok = .true.
    n = 1
    lst_gx(n) = gx
    lst_gy(n) = gy
    do
      passed(gx,gy) = .true.

      call get_nextxy(gx, gy, fdr(gx,gy), gxx, gyy)
      gx = gxx
      gy = gyy

      if( n == size(lst_gx) )then
        call realloc(lst_gx, n*2, clear=.false.)
        call realloc(lst_gy, n*2, clear=.false.)
      endif
      call add(n)
      lst_gx(n) = gx
      lst_gy(n) = gy

      if( passed(gx,gy) )then
        is_ok = .false.
        exit
      endif
      !---------------------------------------------------------
      ! Case: 
      ! 1) Reaches river mouth or
      ! 2) Reaches inland or
      ! 3) Directly reaches ocean
      if( reach(gx,gy) == REACH__RIVERMOUTH .or. &
          reach(gx,gy) == REACH__INLAND .or. &
          reach(gx,gy) == REACH__OCEAN )then
        do i = 1, n
          reach(lst_gx(i),lst_gy(i)) = reach(gx,gy)
        enddo
        exit
      !---------------------------------------------------------
      ! Case: Directly runoff to the ocean (newly found)
      elseif( fdr(gx,gy) == FDR__MISS )then
        do i = 1, n-1
          reach(lst_gx(i),lst_gy(i)) = REACH__OCEAN
        enddo
        exit
      endif

      selectcase( fdr(gx,gy) )
      case( 1_1: )
        continue
      case( FDR__RIVERMOUTH, &
            FDR__INLAND, &
            FDR__MISS, &
            FDR__UNDEF )
        call errend(ERROR_CODE__VALUE, 'fdr == '//str(fdr(gx,gy)))
      case default
        call errend(ERROR_CODE__VALUE, 'fdr == '//str(fdr(gx,gy)))
      endselect
    enddo

    do i = 1, n
      passed(lst_gx(i), lst_gy(i)) = .false.
    enddo

    if( .not. is_ok )then
      call get_nextxy(gx, gy, fdr(gx,gy), gxx, gyy)
      call errnew(ERROR_CODE__CONDITION, &
        'Flow direction is cycling. source: ('//str((/igx,igy/),',')//')'//&
      '\nthis: ('//str((/gx,gy/),',')//'), next: ('//str((/gxx,gyy/),',')//')')
      do jCh = 1, nwk%nCh
        ch => nwk%channel(jCh)
        ci => ch%meshisct
        if( any(ci%gx == gx .and. ci%gy == gy) )then
          call erradd('ch '//str(jCh,dgt(nwk%nCh))//&
            ' intersects ('//str((/gx,gy/),DGT_GXY,',')//')')
        endif
        if( any(ci%gx == gxx .and. ci%gy == gyy) )then
          call erradd('ch '//str(jCh,dgt(nwk%nCh))//&
            ' intersects ('//str((/gxx,gyy/),DGT_GXY,',')//')')
        endif
      enddo

      open(newunit=un, file='tmp/passed.txt', status='replace')
      do i = 1, n
        gx = lst_gx(i)
        gy = lst_gy(i)
        write(un,"(a)") str((/gx,gy/),DGT_GXY)//&
          ' '//str((/center_of_gx(gx),center_of_gy(gy)/),'f20.15')//&
          ' '//str(fdr(gx,gy),2)
        if( passed(gx,gy) ) exit
        passed(gx,gy) = .true.
      enddo
      close(un)
      call errend()
    endif

    call logext()
    !-----------------------------------------------------------
  enddo  ! igx
  enddo  ! igy

  deallocate(passed)
  call realloc(lst_gx, 0)
  call realloc(lst_gy, 0)

  call logext()
  !-------------------------------------------------------------

  call logext()
  !-------------------------------------------------------------
  ! Connect flwdir of the grid that directly outflows to ocean 
  ! to the network
  !-------------------------------------------------------------
  call logent('Connecting flwdir to the network')

  do igy = nwk%gys, nwk%gye
  do igx = nwk%gxs, nwk%gxe
    if( reach(igx,igy) /= REACH__OCEAN ) cycle

    ! Skip if next grid is land
    call get_nextxy(igx, igy, fdr(igx,igy), gxx, gyy)
    if( fdr(gxx,gyy) /= FDR__MISS ) cycle

    gxs = max(igx-1, nwk%gxs)
    gxe = min(igx+1, nwk%gxe)
    gys = max(igy-1, nwk%gys)
    gye = min(igy+1, nwk%gye)
    !-----------------------------------------------------------
    ! Case: REACH__RIVERMOUTH exists around
    if( any(reach(gxs:gxe,gys:gye) == REACH__RIVERMOUTH) )then
      upa_max = 0.d0
      do jgy = gys, gye
      do jgx = gxs, gxe
        if( reach(jgx,jgy) /= REACH__RIVERMOUTH ) cycle
        if( upa(jgx,jgy) > upa_max )then
          upa_max = upa(jgx,jgy)
          kgx = jgx
          kgy = jgy
        endif
      enddo  ! igx
      enddo  ! igy

      if( upa_max == 0.d0 )then
        call errend(ERROR_CODE__CONDITION, &
          'upa_max == 0.0. origin: ('//str((/igx,igy/),',')//')', &
          stp='Case: REACH__RIVERMOUTH exists around')
      endif

      fdr(igx,igy) = get_fdr(igx, igy, kgx, kgy)
      call logmsg(sgxy(igx,igy)//' '//str(fdr(igx,igy))//' -> '//&
                  sgxy(kgx,kgy)//' '//str(fdr(kgx,kgy)))
    !-----------------------------------------------------------
    ! Case: REACH__INLAND exists around
    elseif( any(reach(gxs:gxe,gys:gye) == REACH__INLAND) )then
      upa_max = 0.d0
      do jgy = gys, gye
      do jgx = gxs, gxe
        if( reach(jgx,jgy) /= REACH__INLAND ) cycle
        if( upa(jgx,jgy) > upa_max )then
          upa_max = upa(jgx,jgy)
          kgx = jgx
          kgy = jgy
        endif
      enddo  ! igx
      enddo  ! igy

      if( upa_max == 0.d0 )then
        call errend(ERROR_CODE__CONDITION, &
          'upa_max == 0.0. origin: ('//str((/igx,igy/),',')//')', &
          stp='Case: REACH__INLAND exists around')
      endif

      fdr(igx,igy) = get_fdr(igx, igy, kgx, kgy)
      call logmsg(sgxy(igx,igy)//' '//str(fdr(igx,igy))//' -> '//&
                  sgxy(kgx,kgy)//' '//str(fdr(kgx,kgy)))
    !-----------------------------------------------------------
    ! Case: Neither REACH__RIVERMOUTH nor REACH__INLAND 
    ! exists around
    else
      !---------------------------------------------------------
      ! Case: Ocean grid exists around
      if( any(fdr(gxs:gxe,gys:gye) == FDR__MISS) )then
        fdr(igx,igy) = FDR__RIVERMOUTH
      !---------------------------------------------------------
      ! Case: Ocean grid does not exist around
      else
        fdr(igx,igy) = FDR__INLAND
      endif
    endif
  enddo  ! igx
  enddo  ! igy

  call logmsg('Num. of river mouth : '//str(count(fdr==FDR__RIVERMOUTH))//&
            '\n        inland mouth: '//str(count(fdr==FDR__INLAND)))

  call logext()
  !-------------------------------------------------------------
  ! Remove outlets that have no upper grid
  !-------------------------------------------------------------
  call logent('Removing outlets that have no upper grid')

  do igy = nwk%gys, nwk%gye
  do igx = nwk%gxs, nwk%gxe
    if( fdr(igx,igy) /= FDR__RIVERMOUTH .and. &
        fdr(igx,igy) /= FDR__INLAND ) cycle

    is_ok = .false.
    do jgy = max(igy-1,nwk%gys), min(igy+1,nwk%gye)
    do jgx = max(igx-1,nwk%gxs), min(igx+1,nwk%gxe)
      if( fdr(jgx,jgy) <= 0_1 ) cycle
      call get_nextxy(jgx, jgy, fdr(jgx,jgy), gxx, gyy)
      if( gxx /= igx .or. gyy /= igy ) cycle
      is_ok = .true.
      exit
    enddo  ! jgx
    enddo  ! jgy
    if( is_ok ) cycle

    fdr(igx,igy) = FDR__MISS
    elv(igx,igy) = ELV_MISS
  enddo  ! igx
  enddo  ! igy

  call logmsg('Num. of river mouth : '//str(count(fdr==FDR__RIVERMOUTH))//&
            '\n        inland mouth: '//str(count(fdr==FDR__INLAND)))

  call logext()
  !-------------------------------------------------------------
  ! Modify elevation
  !-------------------------------------------------------------
  call logent('Modifying elevation')

  write(un_report,"(a)") '> modify elevation'
  write(un_report,"(a)") 'gx gy x y lon lat elv_org elv_new'

  allocate(tmpr8(nwk%gxs:nwk%gxe,nwk%gys:nwk%gye))
  tmpr8(:,:) = elv(:,:)

  do igy = nwk%gys, nwk%gye
  do igx = nwk%gxs, nwk%gxe
    if( fdr(igx,igy) < 0_1 ) cycle
    if( elv(igx,igy) /= ELV_MISS ) cycle

    msg = '('//str((/igx,igy/),DGT_GXY,',')//') elv: '//str(elv(igx,igy))

    n = 0
    tmpr8(igx,igy) = 0.d0
    do jgy = max(igy-1,nwk%gys), min(igy+1,nwk%gye)
    do jgx = max(igx-1,nwk%gxs), min(igx+1,nwk%gxe)
      if( elv(jgx,jgy) == ELV_MISS ) cycle
      call add(n)
      call add(tmpr8(igx,igy), elv(jgx,jgy))
    enddo
    enddo
    if( n == 0 )then
      tmpr8(igx,igy) = 0.d0
    else
      call mul(tmpr8(igx,igy), n)
    endif

    call logmsg(trim(msg)//' -> '//str(tmpr8(igx,igy))//' (n='//str(n)//')')

    write(un_report,"(a)") str((/igx,igy/),DGT_GXY,' ')//' '//&
      str((/igx-nwk%gxs+1,igy-nwk%gys+1/),DGT_GXY,' ')//' '//&
      str(center_of_gx(igx),'f12.7')//' '//str(center_of_gy(igy),'f11.7')//' '//&
      str(elv(igx,igy))//' '//str(tmpr8(igx,igy))
  enddo  ! igx
  enddo  ! igy

  write(un_report,"(a)") '/'

  elv(:,:) = tmpr8(:,:)
  deallocate(tmpr8)

  call logext()
  !-------------------------------------------------------------
  ! Validate results
  !-------------------------------------------------------------
  call logent('Validating the results')

  is_ok = .true.
  do igy = nwk%gys, nwk%gye
  do igx = nwk%gxs, nwk%gxe
    selectcase( fdr(igx,igy) )
    case( 1_8:, &
          FDR__RIVERMOUTH, FDR__INLAND )
      if( elv(igx,igy) == ELV_MISS )then
        is_ok = .false.
        exit
      endif
    case( FDR__MISS )
      if( elv(igx,igy) /= ELV_MISS )then
        is_ok = .false.
        exit
      endif
    case default
      call errend(ERROR_CODE__VALUE, 'fdr=='//str(fdr(igx,igy)))
    endselect
  enddo  ! igx
  if( .not. is_ok ) exit
  enddo ! igy

  if( .not. is_ok )then
    call errend(ERROR_CODE__CONDITION, '(gx,gy)=('//str((/igx,igy/),',')//&
      ') fdr='//str(fdr(igx,igy))//' elv='//str(elv(igx,igy))//&
      ' isc='//str(isc(igx,igy)))
  endif

  i = all_sources_reach_outlet(fdr, msg, lst_gx, lst_gy)
  if( i /= 0 )then
    f = 'tmp/error.txt'
    open(newunit=un, file=f, status='replace')
    write(un,"(a)") msg
    write(un,"(a)") 'gx gy lon lat fdr'
    do i = 1, size(lst_gx)
      gx = lst_gx(i) + nwk%gxs - 1
      gy = lst_gy(i) + nwk%gys - 1
      write(un,"(a)") str((/gx,gy/),DGT_GXY)//' '//&
        str((/center_of_gx(gx),center_of_gy(gy)/),'f20.15')//' '//&
        str(fdr(gx,gy))
    enddo
    close(un)

    call errend(ERROR_CODE__CONDITION, 'Error('//str(i)//&
      ') There is a source that does not reach any outlet. '//&
      'See for detail: '//str(f_error))
  endif

  call realloc(lst_gx, 0)
  call realloc(lst_gy, 0)

  call logext()
  !-------------------------------------------------------------
  ! Output
  !-------------------------------------------------------------
  call logent('Saving data')

  f = get_f_network_mesh(resl, 'dir', id, dir=dir1_fdr_out, opt_var=dir2_fdr_out)
  call logmsg('Writing '//dataPath(f))
  call mkdir(dirname(f))
  call wbin(fdr, f, replace=.true.)

  f = get_f_network_mesh(resl, 'elv', id, dir=dir1_elv_out, opt_var=dir2_elv_out)
  call logmsg('Writing '//dataPath(f))
  call mkdir(dirname(f))
  call wbin(elv, f, dtype=DTYPE_REAL, replace=.true.)

  f = get_f_network_mesh(resl, 'isc', id)
  call logmsg('Writing '//dataPath(f))
  call mkdir(dirname(f))
  call wbin(isc, f, dtype=DTYPE_INT1, replace=.true.)

  call logmsg('Saved '//dataPath(f_report))
  close(un_report)

  call logext()
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  deallocate(reach)
  deallocate(isc)
  deallocate(fdr)
  deallocate(elv)

  call realloc(lst_gx, 0)
  call realloc(lst_gy, 0)
  call realloc(lst_leng, 0)
  call realloc(lst_counted, 0)
  call realloc(lst_lon, 0)
  call realloc(lst_lat, 0)
  call realloc(lst_jCh, 0)
  call realloc(lst_jNode, 0)
  call realloc(arg, 0)

  deallocate(msg)
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end subroutine fitFlwDirToNetwork__network
!===============================================================
!
!===============================================================
subroutine update_list_isct(nMesh, lst_gx, lst_gy, lst_leng, isct)
  use c2_jflw_const
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'update_list_isct'
  integer, intent(inout) :: nMesh
  integer, pointer :: lst_gx(:), lst_gy(:)  ! inout
  real(8), pointer :: lst_leng(:)  ! inout
  type(meshisct_), intent(in) :: isct

  integer :: iMesh

  do iMesh = 1, isct%n
    if( size(lst_gx) == nMesh )then
      call realloc(lst_gx, nMesh*2, clear=.false.)
      call realloc(lst_gy, nMesh*2, clear=.false.)
      call realloc(lst_leng, nMesh*2, clear=.false.)
    endif
    call add(nMesh)
    lst_gx(nMesh) = isct%gx(iMesh)
    lst_gy(nMesh) = isct%gy(iMesh)
    lst_leng(nMesh) = isct%val(iMesh)
    if( nMesh > 1 )then
      if( abs(lst_gx(nMesh) - lst_gx(nMesh-1)) > 1 .or. &
          abs(lst_gy(nMesh) - lst_gy(nMesh-1)) > 1 )then
        call errend(ERROR_CODE__CONDITION, &
          'Discontinuition was found in the intersection.'//&
        '\ncurrent: #'//str(nMesh-1)//&
          '('//str((/lst_gx(nMesh-1),lst_gy(nMesh-1)/),DGT_GXY,',')//')'//&
        '\nnext : #'//str(iMesh)//&
          '('//str((/isct%gx(iMesh),isct%gy(iMesh)/),DGT_GXY,',')//')'//&
        '\nisct x: '//str(isct%gx,DGT_GXY)//&
        '\n     y: '//str(isct%gy,DGT_GXY), &
        MODNAM, PRCNAM)
      endif
    endif
  enddo  ! iMesh
end subroutine update_list_isct
!===============================================================
!
!===============================================================
subroutine make_continuous_mesh_line(&
  nMesh, lst_gx, lst_gy, lst_leng, mesh_size, &
  debug_this &
)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'make_continuous_mesh_line'
  integer, intent(inout) :: nMesh
  integer, pointer :: lst_gx(:), lst_gy(:)  ! inout
  real(8), pointer :: lst_leng(:)  ! inout
  real(8), pointer :: mesh_size(:)  ! in (gys:gye)
  logical, intent(in) :: debug_this

  logical, allocatable :: lst_counted(:)
  real(8) :: leng_mesh
  integer :: iMesh, jMesh, kMesh
  integer :: gx, gy, gxx, gyy
  logical :: is_updated

  character(32) :: opt

  opt = '-p -x2'
  if( debug_this ) opt = ''

  call logbgn(PRCNAM, MODNAM, opt)
  !-------------------------------------------------------------
  ! Integrate intersections with same mesh
  !-------------------------------------------------------------
  call logent('Integrating intersections with same mesh', opt=opt)
  !call logmsg('Meshes: '//str(nMesh)//' leng: '//str(sum(lst_leng(:nMesh))))

  is_updated = .true.
  iMesh = 1
  do jMesh = 2, nMesh
    if( lst_gx(jMesh) == lst_gx(iMesh) .and. &
        lst_gy(jMesh) == lst_gy(iMesh) )then
      !call logmsg('integ mesh#'//str(jMesh,dgt(nMesh))//' to mesh#'//str(iMesh,dgt(nMesh)))
      call add(lst_leng(iMesh), lst_leng(jMesh))
      lst_gx(jMesh) = 0
      is_updated = .true.
    else
      iMesh = jMesh
    endif
  enddo  ! jMesh

  iMesh = 0
  do jMesh = 1, nMesh
    if( lst_gx(jMesh) == 0 ) cycle
    call add(iMesh)
    lst_gx(iMesh) = lst_gx(jMesh)
    lst_gy(iMesh) = lst_gy(jMesh)
    lst_leng(iMesh) = lst_leng(jMesh)
  enddo
  nMesh = iMesh

  do iMesh = 2, nMesh
    if( lst_gx(iMesh) == lst_gx(iMesh-1) .and. &
        lst_gy(iMesh) == lst_gy(iMesh-1) )then
      call errend(ERROR_CODE__CONDITION, &
        'mesh#'//str(iMesh)//&
        ' Same pair of (x,y): ('//str((/lst_gx(iMesh),lst_gy(iMesh)/),',')//')')
    endif
  enddo
  !call logmsg('Meshes: '//str(nMesh)//' leng: '//str(sum(lst_leng(:nMesh))))

!do iMesh = 1, nMesh
!  if( lst_gx(iMesh) == gx1 .and. lst_gy(iMesh) == gy1 .or. &
!      lst_gx(iMesh) == gx2 .and. lst_gy(iMesh) == gy2 )then
!    call logmsg('make_continuous_mesh_line (org) ('//str((/lst_gx(iMesh),lst_gy(iMesh)/),',')//&
!      ') iMesh '//str(iMesh)//'/'//str(nMesh))
!  endif
!enddo

  call logext()
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  allocate(lst_counted(nMesh))
  do iMesh = 1, nMesh
    lst_counted(iMesh) = is_counted(lst_leng(iMesh), mesh_size(lst_gy(iMesh)))
  enddo  ! iMesh

  !call logmsg('Meshes where isct > thresh: '//str(count(lst_counted(:nMesh))))
  !-------------------------------------------------------------
  ! Temporarily set the end points as counted
  !-------------------------------------------------------------
  lst_counted(1) = .true.
  lst_counted(nMesh) = .true.
  !-------------------------------------------------------------
  ! Make the line of intersecting meshes continuous
  !-------------------------------------------------------------
  call logent('Making the line of intersecting meshes continuous', opt=opt)

  is_updated = .true.
  do while( is_updated )
    is_updated = .false.
    iMesh = 1
    jMesh = min(1, nMesh-1)
    do while( jMesh < nMesh )
      call add(jMesh)
      do while( .not. lst_counted(jMesh) )
        call add(jMesh)
      enddo

      if( abs(lst_gx(jMesh) - lst_gx(iMesh)) > 1 .or. &
          abs(lst_gy(jMesh) - lst_gy(iMesh)) > 1 )then
        kMesh = iMesh + maxloc(lst_leng(iMesh+1:jMesh-1),1)
        !call logmsg(&
        !  str(iMesh,dgt(nMesh))//' ('//str((/lst_gx(iMesh),lst_gy(iMesh)/),DGT_GXY,',')//') - '//&
        !  str(kMesh,dgt(nMesh))//' ('//str((/lst_gx(kMesh),lst_gy(kMesh)/),DGT_GXY,',')//') - '//&
        !  str(jMesh,dgt(nMesh))//' ('//str((/lst_gx(jMesh),lst_gy(jMesh)/),DGT_GXY,',')//')')
        if( lst_counted(kMesh) )then
          call errend(ERROR_CODE__CONDITION, &
            'Mesh#'//str(kMesh)//' has already been counted.')
        endif
        lst_counted(kMesh) = .true.
        is_updated = .true.
      endif

      iMesh = jMesh
    enddo  ! jMesh
  enddo  ! while is_updated

  call logext()
  !-------------------------------------------------------------
  ! Restore the end points
  !-------------------------------------------------------------
  !lst_counted(1) = is_counted(lst_leng(1), mesh_size(lst_gy(1)))
  !lst_counted(nMesh) = is_counted(lst_leng(nMesh), mesh_size(lst_gy(nMesh)))

  leng_mesh = sum(lst_leng(:nMesh), mask=lst_counted(:nMesh))
  !-------------------------------------------------------------
  ! Remove uncounted elements
  !-------------------------------------------------------------
  call logent('Removing uncounted elements', opt=opt)

  iMesh = 0
  do jMesh = 1, nMesh
    if( .not. lst_counted(jMesh) ) cycle
    call add(iMesh)
    lst_gx(iMesh) = lst_gx(jMesh)
    lst_gy(iMesh) = lst_gy(jMesh)
    lst_leng(iMesh) = lst_leng(jMesh)
    lst_counted(jMesh) = .false.
    lst_counted(iMesh) = .true.
  enddo  ! jMesh
  nMesh = iMesh

  call assert_mesh_leng_unchanged(&
    lst_leng(:nMesh), lst_counted(:nMesh), leng_mesh, &
    'remove uncounted elements' &
  )

  call logext()
  !-------------------------------------------------------------
  ! Merge same meshes
  !-------------------------------------------------------------
  call logent('Merging same meshes', opt=opt)

  iMesh = 1
  do jMesh = 2, nMesh
    if( lst_gx(jMesh) == lst_gx(iMesh) .and. lst_gy(jMesh) == lst_gy(iMesh) )then
      call add(lst_leng(iMesh), lst_leng(jMesh))
      lst_counted(jMesh) = .false.
    else
      iMesh = jMesh
    endif
  enddo
  nMesh = iMesh

  call assert_mesh_leng_unchanged(&
    lst_leng(:nMesh), lst_counted(:nMesh), leng_mesh, &
    'merge same mesh' &
  )

  call logext()
  !-------------------------------------------------------------
  ! Remove empty slots
  !-------------------------------------------------------------
  call logent('Removing empty slots', opt=opt)

  iMesh = 0
  do jMesh = 1, nMesh
    if( .not. lst_counted(jMesh) ) cycle
    call add(iMesh)
    lst_gx(iMesh) = lst_gx(jMesh)
    lst_gy(iMesh) = lst_gy(jMesh)
    lst_leng(iMesh) = lst_leng(jMesh)
    lst_counted(iMesh) = .true.
  enddo  ! jMesh
  nMesh = iMesh

  call assert_mesh_leng_unchanged(&
    lst_leng(:nMesh), lst_counted(:nMesh), leng_mesh, &
    'remove empty slots' &
  )

  call logext()
  !-------------------------------------------------------------
  ! Validate results
  !-------------------------------------------------------------
  call logent('Validating results', opt=opt)

  do iMesh = 1, nMesh-1
    gx = lst_gx(iMesh)
    gy = lst_gy(iMesh)
    gxx = lst_gx(iMesh+1)
    gyy = lst_gy(iMesh+1)

    if( gx == gxx .and. gy == gyy )then
      call errend(ERROR_CODE__CONDITION, &
        'Pairs of same grids were found in the list.'//&
      '\ngrid#'//str(iMesh)//' ('//str((/gx,gy/),',')//')'//&
      '\ngrid#'//str(iMesh+1)//' ('//str((/gxx,gyy/),',')//')')
    elseif( abs(gxx-gx) > 1 .or. abs(gyy-gy) > 1 )then
      call errend(ERROR_CODE__CONDITION, &
        'Two grids are distant more than 2 grids.'//&
      '\ngrid#'//str(iMesh)//' ('//str((/gx,gy/),',')//')'//&
      '\ngrid#'//str(iMesh+1)//' ('//str((/gxx,gyy/),',')//')')
    endif
  enddo

!do iMesh = 1, nMesh
!  if( lst_gx(iMesh) == gx1 .and. lst_gy(iMesh) == gy1 .or. &
!      lst_gx(iMesh) == gx2 .and. lst_gy(iMesh) == gy2 )then
!    call logmsg('make_continuous_mesh_line (new) ('//str((/lst_gx(iMesh),lst_gy(iMesh)/),',')//')')
!  endif
!enddo

  call logext()
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  deallocate(lst_counted)
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end subroutine make_continuous_mesh_line
!===============================================================
!
!===============================================================
subroutine assert_mesh_leng_unchanged(&
  lst_leng, lst_counted, leng_mesh, step &
)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'assert_mesh_leng_unchanged'
  real(8), intent(in) :: lst_leng(:)
  logical, intent(in) :: lst_counted(:)
  real(8), intent(in) :: leng_mesh
  character(*), intent(in) :: step

  real(8) :: leng_mesh_new
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  leng_mesh_new = sum(lst_leng(:), mask=lst_counted(:))

  if( leng_mesh == 0.d0 )then
    if( leng_mesh_new > 0.d0 )then
      call errend(ERROR_CODE__CONDITION, &
        'leng_mesh '//str(leng_mesh)//' -> '//str(leng_mesh_new)//&
      '\nstep: "'//str(step)//'"', &
        MODNAM, PRCNAM)
    endif
  elseif( abs(leng_mesh_new - leng_mesh) / leng_mesh > 1d-6 )then
    call errend(ERROR_CODE__CONDITION, &
      'leng_mesh '//str(leng_mesh)//' -> '//str(leng_mesh_new)//&
      '\nstep: "'//str(step)//'"', &
        MODNAM, PRCNAM)
  endif
end subroutine assert_mesh_leng_unchanged
!===============================================================
!
!===============================================================
logical function is_counted(leng, mesh_size) result(res)
  implicit none
  real(8), intent(in) :: leng
  real(8), intent(in) :: mesh_size

  real(8), parameter :: THRESH_MESHSIZE_FRAC = 1.d0

  res = leng > mesh_size * THRESH_MESHSIZE_FRAC
end function is_counted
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
subroutine copy_cmnnwk(cmn, nwk)
  implicit none
  type(cmn_network_), intent(in) :: cmn
  type(network_), intent(out) :: nwk

  type(cmn_channel_), pointer :: cch
  type(cmn_node_), pointer :: cnode
  type(cmn_nwknode_), pointer :: cnwknode
  type(channel_), pointer :: ch
  type(node_), pointer :: node
  type(nwknode_), pointer :: nwknode
  integer :: jCh
  integer :: jNode, iNode

  nwk%id = cmn%id

  nwk%nCh = cmn%nCh
  allocate(nwk%channel(nwk%nCh))
  do jCh = 1, nwk%nCh
    cch => cmn%channel_(jCh)
    ch => nwk%channel(jCh)

    ch%n = cch%n
    allocate(ch%lon(ch%n))
    allocate(ch%lat(ch%n))
    ch%lon(:) = cch%lon(:)
    ch%lat(:) = cch%lat(:)

    ch%leng = cch%leng

    allocate(ch%node(2))
    do jNode = 1, 2
      cnode => cch%node_(jNode)
      node => ch%node(jNode)
      node%lon = cnode%lon
      node%lat = cnode%lat
      node%typ = cnode%typ
      node%elv = cnode%elv
      node%downleng = cnode%downleng
      node%iNode = cnode%iNode
    enddo  ! jNode/
  enddo  ! jCh/

  nwk%nNode = cmn%nNode
  allocate(nwk%node(nwk%nNode))
  do iNode = 1, nwk%nNode
    cnwknode => cmn%node_(iNode)
    nwknode => nwk%node(iNode)

    nwknode%lon        = cnwknode%lon
    nwknode%lat        = cnwknode%lat
    nwknode%typ        = cnwknode%typ
    nwknode%elv        = cnwknode%elv
    nwknode%downleng   = cnwknode%downleng
    nwknode%iNode_down = cnwknode%iNode_down
    nwknode%jCh_down   = cnwknode%jCh_down
    nwknode%nCh = cnwknode%nCh
    allocate(nwknode%jNode(nwknode%nCh))
    allocate(nwknode%iNode(nwknode%nCh))
    allocate(nwknode%jCh(nwknode%nCh))
    nwknode%jCh(:)   = cnwknode%jCh(:)
    nwknode%jNode(:) = cnwknode%jNode(:)
    nwknode%iNode(:) = cnwknode%iNode(:)
  enddo  ! iNode
end subroutine copy_cmnnwk
!===============================================================
!
!===============================================================
end module mod_fitflwdir
