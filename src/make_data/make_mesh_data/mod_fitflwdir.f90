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
  public :: fitFlwDirToRiverNetwork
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
subroutine fitFlwDirToRiverNetwork(&
  networkType, resl, modification, id, &
  overwrite &
)
  use c3_strnk_io, only: &
    strnk_get_f_lst_networks_channel
  use c3_jflw_const
  use c3_joint_data, only: &
    get_varopt
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'fitFlwDirToRiverNetwork'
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

  call fitFlwDirToRiverNetwork__network(&
    resl, id, &
    dir1_elv_in , dir2_elv_in , dir1_fdr_in , dir2_fdr_in , &
    dir1_elv_out, dir2_elv_out, dir1_fdr_out, dir2_fdr_out, &
    overwrite &
  )
end subroutine core
!---------------------------------------------------------------
end subroutine fitFlwDirToRiverNetwork
!===============================================================
!
!===============================================================
subroutine fitFlwDirToRiverNetwork__network(&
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
  character(CLEN_PROC), parameter :: PRCNAM = 'fitFlwDirToRiverNetwork__network'
  character(*), intent(in) :: resl
  character(*), intent(in) :: id
  character(*), intent(in) :: dir1_elv_in , dir2_elv_in , dir1_fdr_in , dir2_fdr_in , &
                              dir1_elv_out, dir2_elv_out, dir1_fdr_out, dir2_fdr_out
  logical     , intent(in) :: overwrite

  type(network_) :: nwk
  type(channel_), pointer :: ch, ch2
  type(meshisct_), pointer :: ci, ci2
  type(meshisct_), pointer :: cc, cc2
  type(nwknode_), pointer :: nwknode, nwknode2
  type(cmn_network_) :: cmnnwk
  integer(1), allocatable :: isc(:,:)  !(xs:xe,ys:ye)
  integer(1), allocatable :: rel(:,:)  !(xs:xe,ys:ye)
  integer(1), allocatable :: fdr(:,:)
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
  integer :: jCh, jCh2, jjCh
  integer :: is, ie
  integer :: iNode, iiNode
  integer :: nMesh, iMesh, jMesh, kMesh
  logical :: is_updated
  logical :: is_ok
  integer :: igx, igy, jgx, jgy, kgx, kgy, gx, gy, gxx, gyy
  integer :: gx_next, gy_next
  integer :: n, i
  real(8) :: dist, dist_min
  real(8) :: angle_in, angle_target
  real(8) :: angle_join, angle_join_min
  real(8), pointer :: lst_lon(:), lst_lat(:)
  integer, pointer :: lst_jCh(:), lst_jNode(:)
  integer, pointer :: arg(:)
  integer :: stat

  integer :: iter
  integer :: info

  character(CLEN_PATH) :: f, f_report
  integer :: un, un_report
  character(CLEN_LINE) :: msg

  integer, parameter :: THRESH_ITER = 10000

  integer(1), parameter :: REACH__RIVERMOUTH = 1
  integer(1), parameter :: REACH__INLAND     = 2
  integer(1), parameter :: REACH__OCEAN      = 3
  integer(1), parameter :: REACH__SOURCE     = -1
  integer(1), parameter :: REACH__MISS       = -2
  integer(1), parameter :: REACH__UNDEF      = -99

  logical :: debug_this = .false.
  integer :: jCh_debug = 8992
  integer :: gx1, gy1, gx2, gy2

  gx1 = 63567; gy1 = 35885
  gx2 = 63568; gy2 = 35885

  call logbgn(PRCNAM, MODNAM, '-p')
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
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
  allocate(elv(nwk%gxs:nwk%gxe,nwk%gys:nwk%gye))
  allocate(rel(nwk%gxs:nwk%gxe,nwk%gys:nwk%gye))

  f = get_f_network_mesh(resl, 'dir', id, dir=dir1_fdr_in, opt_var=dir2_fdr_in)
  call logmsg('Reading '//dataPath(f))
  call rbin(fdr, f)

  f = get_f_network_mesh(resl, 'elv', id, dir=dir1_elv_in, opt_var=dir2_elv_in)
  call logmsg('Reading '//dataPath(f))
  call rbin(elv, f, dtype=DTYPE_REAL)

  f = get_f_network_mesh(resl, 'rel', id)
  call logmsg('Reading '//dataPath(f))
  call rbin(rel, f)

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

  allocate(isc(nwk%gxs:nwk%gxe,nwk%gys:nwk%gye))
  isc(:,:) = MESHISCT__NO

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
    ! Modify flwdir
    !-----------------------------------------------------------
!    do iMesh = 1, nMesh-1

!if( lst_gx(iMesh) == gx1 .and. lst_gy(iMesh) == gy1 .or. &
!    lst_gx(iMesh) == gx2 .and. lst_gy(iMesh) == gy2 .or. &
!    lst_gx(iMesh+1) == gx1 .and. lst_gy(iMesh+1) == gy1 .or. &
!    lst_gx(iMesh+1) == gx2 .and. lst_gy(iMesh+1) == gy2 )then
!  call logmsg('('//str((/lst_gx(iMesh),lst_gy(iMesh)/),',')//') - ('//&
!    str((/lst_gx(iMesh+1),lst_gy(iMesh+1)/),',')//')')
!endif

!      fdr(lst_gx(iMesh),lst_gy(iMesh)) &
!      = get_fdr(lst_gx(iMesh), lst_gy(iMesh), lst_gx(iMesh+1), lst_gy(iMesh+1))
!    enddo  ! iMesh

!    gx = lst_gx(nMesh)
!    gy = lst_gy(nMesh)
!    if( fdr(gx,gy) /= FDR__RIVERMOUTH )then
!      call logmsg('fdr('//str((/gx,gy/),',')//') '//str(fdr(gx,gy))//' -> river mouth')
!      fdr(gx,gy) = FDR__RIVERMOUTH
!    endif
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
      isc(lst_gx(iMesh),lst_gy(iMesh)) = MESHISCT__NETWORK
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
  ! Modify flwdir on the bifurcation channels
  !-------------------------------------------------------------
  call logent('Modifying flwdir on the bifurcation channels')

  ! Sort channels in the descending order of the length
  n = 0
  call realloc(lst_jCh, nwk%nCh)
  call realloc(lst_leng, nwk%nCh)
  do jCh = 1, nwk%nCh
    ch => nwk%channel(jCh)
    if( ch%is_main ) cycle
    call add(n)
    lst_jCh(n) = jCh
    lst_leng(n) = ch%leng
  enddo  ! jCh
  if( n > 0 )then
    allocate(arg(n))
    call argsort(lst_leng(:n), arg)
    call sort(lst_jCh(:n), arg)
    call reverse(lst_jCh(:n))
    deallocate(arg)
  endif

  call realloc(lst_leng, nMesh)

  do jjCh = 1, n
    jCh = lst_jCh(jjCh)
    ch => nwk%channel(jCh)
    ci => ch%meshisct
    cc => ch%meshisct_core

debug_this = jCh == jCh_debug
if( debug_this )then
  call logmsg('ch#'//str(jCh)//' leng '//str(ch%leng))
endif
    !-----------------------------------------------------------
    ! Rasterize the channel
    !-----------------------------------------------------------
    if( ch%node(1)%downleng < ch%node(2)%downleng )then
      call errend(ERROR_CODE__CONDITION, 'negative chdir')
    endif

    nMesh = 0
    call update_list_isct(nMesh, lst_gx, lst_gy, lst_leng, ci)

    call make_continuous_mesh_line(&
      nMesh, lst_gx, lst_gy, lst_leng, mesh_size, &
      debug_this &
    )
    !-----------------------------------------------------------
    ! Modify flwdir
    !-----------------------------------------------------------
    do iMesh = 1, nMesh-1
      gx = lst_gx(iMesh)
      gy = lst_gy(iMesh)
      gxx = lst_gx(iMesh+1)
      gyy = lst_gy(iMesh+1)

!if( debug_this )then
!  if( gx == gx1 .and. gy == gy1 .or. &
!      gx == gx2 .and. gy == gy2 .or. &
!      gxx == gx1 .and. gyy == gy1 .or. &
!      gxx == gx2 .and. gyy == gy2 )then
!    call logmsg('ch '//str(jCh)//' ('//str((/gx,gy/),',')//') isc '//str(isc(gx,gy))//&
!       ' - ('//str((/gxx,gyy/),',')//') isc '//str(isc(gxx,gyy)))
!  endif
!endif

      if( isc(gx,gy) == MESHISCT__NETWORK )then
        lst_gx(iMesh) = 0
        cycle
      elseif( isc(gxx,gyy) /= MESHISCT__NO )then
        call get_nextxy(gxx, gyy, fdr(gxx,gyy), kgx, kgy)
!if( debug_this )then
!  call logmsg('now ('//str((/gxx,gyy/),',')//') -> ('//str((/kgx,kgy/),',')//')')
!endif
        if( kgx == gx .and. kgy == gy )then
          lst_gx(iMesh) = 0
          cycle
        endif
      endif

      fdr(gx,gy) = get_fdr(gx, gy, gxx, gyy)
      if( fdr(gx,gy) <= 0_1 )then
        call errend(ERROR_CODE__VALUE, 'fdr <= 0')
      endif
!if( gx == gx1 .and. gy == gy1 .or. &
!    gx == gx2 .and. gy == gy2 )then
!  call logmsg('ch '//str(jCh)//&
!    ' ('//str((/gx,gy/),',')//') -> ('//str((/gxx,gyy/),',')//') fdr: '//str(fdr(gx,gy)))
!endif
    enddo  ! iMesh

    cc%n = 0
    do iMesh = 1, nMesh-1
      if( lst_gx(iMesh) == 0 ) cycle
      isc(lst_gx(iMesh),lst_gy(iMesh)) = MESHISCT__ISOLATED
      call add(cc%n)
    enddo
  enddo  ! jjCh

!call logmsg('fdr('//str((/gx1,gy1/),',')//'): '//str(fdr(gx1,gy1)))
!call logmsg('fdr('//str((/gx2,gy2/),',')//'): '//str(fdr(gx2,gy2)))

  call logext()
  !-------------------------------------------------------------
  ! Connect flwdir from bifurcation channel to main channel
  !-------------------------------------------------------------
  call logent('Connecting flwdir from bifurcation to main')

  do jjCh = 1, n
    jCh = lst_jCh(jjCh)
    ch => nwk%channel(jCh)
    ci => ch%meshisct

    gx = ci%gx(ci%n)
    gy = ci%gy(ci%n)

debug_this = jCh == jCh_debug
if( debug_this )then
  call logmsg('ch '//str(jCh))
endif

    jCh2 = nwk%node(ch%node(2)%iNode)%jCh_down
    ch2 => nwk%channel(jCh2)
    ci2 => ch2%meshisct
    cc2 => ch2%meshisct_core
!    call logmsg('ch '//str(jCh)//' -> ch '//str(jCh2))

    ! downstream is not main channel
    if( .not. ch2%is_main ) cycle

    nMesh = 1
    lst_gx(1) = gx
    lst_gy(1) = gy
    lst_leng(1) = ci%val(ci%n)
    ch2 => ch
    do
      jCh2 = nwk%node(ch2%node(2)%iNode)%jCh_down
      ch2 => nwk%channel(jCh2)
      ci2 => ch2%meshisct
      cc2 => ch2%meshisct_core
      call update_list_isct(nMesh, lst_gx, lst_gy, lst_leng, ci2)
      if( cc2%n > 0 )then
        if( any(cc2%gx(:cc2%n) /= gx .and. cc2%gy(:cc2%n) /= gy) ) exit
      endif
      if( ch2%node(2)%downleng == 0.d0 )then
        call errend(ERROR_CODE__CONDITION, &
          'Reached ocean before finding the mesh of main channel')
      endif
    enddo

!if( debug_this )then
!  call logmsg('concatenated')
!  do iMesh = 1, nMesh
!    call logmsg('  ('//str((/lst_gx(iMesh),lst_gy(iMesh)/),DGT_GXY,',')//')')
!  enddo
!endif

    call make_continuous_mesh_line(&
      nMesh, lst_gx, lst_gy, lst_leng, mesh_size, &
      debug_this &
    )

!if( debug_this )then
!  call logmsg('aggregated')
!  do iMesh = 1, nMesh
!    call logmsg('  ('//str((/lst_gx(iMesh),lst_gy(iMesh)/),DGT_GXY,',')//')')
!  enddo
!endif

    gxx = lst_gx(2)
    gyy = lst_gy(2)
    if( fdr(gxx,gyy) > 0_1 )then
      call get_nextxy(gxx, gyy, fdr(gxx,gyy), kgx, kgy)
    else
      kgx = 0
      kgy = 0
    endif

    if( gx /= kgx .or. gy /= kgy )then
      fdr(gx,gy) = get_fdr(gx, gy, gxx, gyy)
      call logmsg('ch#'//str(jCh,dgt(nwk%nCh))//': updated. '//&
        sgxy(gx,gy)//' - '//sgxy(gxx,gyy)//' - '//sgxy(kgx,kgy))
    else
      call get_nextxy(gx, gy, fdr(gx,gy), kgx, kgy)
      call logmsg('ch#'//str(jCh)//': not updated'//&
      '\n  path '//sgxy(lst_gx(1),lst_gy(1))//' - '//&
        sgxy(lst_gx(2),lst_gy(2))//' - ...'//&
      '\n  '//sgxy(gx,gy)//' - '//sgxy(kgx,kgy)//' fdr '//str(fdr(gx,gy))//&
      '\n  '//sgxy(gxx,gyy)//' - '//sgxy(gx,gy)//' fdr '//str(fdr(gxx,gyy)))
    endif
  enddo  ! jjCh

  call realloc(lst_jCh, 0)
  call realloc(lst_leng, 0)

  deallocate(mesh_size)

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

  reach(:,:) = REACH__UNDEF
  do igy = nwk%gys, nwk%gye
  do igx = nwk%gxs, nwk%gxe
    if( rel(igx,igy) <= 0_1 .and. isc(igx,igy) > 0_1 )then
      call errend(ERROR_CODE__CONDITION, 'rel <= 0 but isc > 0')
    endif

    if( rel(igx,igy) <= 0_1 ) cycle

    if( fdr(igx,igy) <= 0_1 ) cycle
    call get_nextxy(igx, igy, fdr(igx,igy), gxx, gyy)

    reach(gxx,gyy) = REACH__SOURCE
  enddo  ! igx
  enddo  ! igy

  call logext()

  ! Mask grids that does not reach oceans
  !-------------------------------------------------------------
  call logent('Making a mask')

  do igy = nwk%gys, nwk%gye
  do igx = nwk%gxs, nwk%gxe
    if( fdr(igx,igy) == FDR__RIVERMOUTH )then
      reach(igx,igy) = REACH__RIVERMOUTH
    elseif( fdr(igx,igy) == FDR__INLAND )then
      reach(igx,igy) = REACH__INLAND
    elseif( reach(igx,igy) == REACH__SOURCE )then
      continue
    elseif( rel(igx,igy) <= 0_1 )then
      reach(igx,igy) = REACH__MISS
    else
      reach(igx,igy) = REACH__UNDEF
    endif
  enddo  ! igx
  enddo  ! igy

  allocate(passed(nwk%gxs:nwk%gxe,nwk%gys:nwk%gye))
  passed = .false.

  n = nwk%nx + nwk%ny
  call realloc(lst_gx, n, clear=.true.)
  call realloc(lst_gy, n, clear=.true.)

  do igy = nwk%gys, nwk%gye
  do igx = nwk%gxs, nwk%gxe
    if( reach(igx,igy) == REACH__SOURCE .and. fdr(igx,igy) == FDR__MISS )then
      !call logmsg('ocean '//slonlat(center_of_gx(igx),center_of_gy(igy)))
      reach(igx,igy) = REACH__RIVERMOUTH
    endif
  enddo
  enddo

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
      ! Case: River mouth
      if( reach(gx,gy) == REACH__RIVERMOUTH )then
        reach(igx,igy) = REACH__RIVERMOUTH
        exit
      !---------------------------------------------------------
      ! Case: Inland outlet
      elseif( reach(gx,gy) == REACH__INLAND )then
        reach(igx,igy) = REACH__INLAND
        exit
      !---------------------------------------------------------
      ! Case: Directly runoff to the ocean
      elseif( rel(gx,gy) <= 0_1 )then
        reach(igx,igy) = REACH__OCEAN
        reach(gx,gy) = REACH__OCEAN
        exit
      !---------------------------------------------------------
      ! Case: rel > 0 and fdr == miss
      ! - Modified to river mouth later
      elseif( fdr(gx,gy) == FDR__MISS )then
        reach(igx,igy) = REACH__RIVERMOUTH
        reach(gx,gy) = REACH__RIVERMOUTH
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
    ! Update the mask
    !-----------------------------------------------------------
    call logent('Updating the mask', opt='-p')

    selectcase( reach(igx,igy) )
    case( REACH__RIVERMOUTH, &
          REACH__INLAND, &
          REACH__OCEAN )
      gx = igx
      gy = igy
      do
        call get_nextxy(gx, gy, fdr(gx,gy), gxx, gyy)
        gx = gxx
        gy = gyy
        if( reach(gx,gy) > 0_1 ) exit
        reach(gx,gy) = reach(igx,igy)
      enddo
    case( REACH__SOURCE, &
          REACH__UNDEF )
      call errend(ERROR_CODE__VALUE, 'reach == '//str(reach(gx,gy)))
    case default
      call errend(ERROR_CODE__VALUE, 'reach == '//str(reach(gx,gy)))
    endselect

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
  ! Connect flwdir to the network that reaches outlet
  !-------------------------------------------------------------
  call logent('Connecting flwdir to the network that reaches outlet')

!  do igy = nwk%gys, nwk%gye
!  do igx = nwk%gxs, nwk%gxe
!    if( fdr(igx,igy) <= 0_1 ) cycle
!    call get_nextxy(igx, igy, fdr(igx,igy), gxx, gyy)
!    if( fdr(gxx,gyy) == FDR__MISS )then
!      call logmsg(sgxy(igx,igy)//' -> ocean')
!    endif
!  enddo
!  enddo
!stop

  do igy = nwk%gys, nwk%gye
  do igx = nwk%gxs, nwk%gxe
    if( rel(igx,igy) <= 0_1 ) cycle

    selectcase( fdr(igx,igy) )
    !-----------------------------------------------------------
    ! Case: Ocean
    case( FDR__MISS )
!      call logmsg('Modifying: '//&
!        '('//str((/igx,igy/),DGT_GXY,',')//')'//&
!        ' rel '//str(rel(igx,igy),2)//' isc '//str(isc(igx,igy),1)//&
!        ' -> ocean')
!      call logmsg('  Set to river mouth')
!
!      fdr(igx,igy) = FDR__RIVERMOUTH
    !-----------------------------------------------------------
    ! Case: Outlet
    case( FDR__RIVERMOUTH, &
          FDR__INLAND )
      continue
    !-----------------------------------------------------------
    ! Case: Downstream exists
    case( 1_1: )
      call get_nextxy(igx, igy, fdr(igx,igy), gxx, gyy)
      !---------------------------------------------------------
      ! Case: Next $rel is ISCT or REACH
      !---------------------------------------------------------
      if( rel(gxx,gyy) > 0_1 )then
        !-------------------------------------------------------
        ! Overwrite flwdir with RIVERMOUTH is next is ocean
        !-------------------------------------------------------
        if( fdr(gxx,gyy) == FDR__MISS )then
          call logmsg(sgxy(igx,igy)//' directly reaches ocean; flwdir is updated to rivermouth.')
          fdr(igx,igy) = FDR__RIVERMOUTH
        endif

        cycle
      endif
      !---------------------------------------------------------
      ! Case: Next $rel is other than ISCT or REACH
      !---------------------------------------------------------
      call logmsg(sgxy(igx,igy)//' rel '//str(rel(igx,igy),2)//' isc '//str(isc(igx,igy),1)//&
          ' -> '//sgxy(gxx,gyy)//' rel '//str(rel(gxx,gyy),2)//' isc '//str(isc(gxx,gyy),1))

      if( rel(igx,igy) == NWKMESHREL__OUT .neqv. rel(gxx,gyy) == NWKMESHREL__OCEAN )then
        call errend(ERROR_CODE__CONDITION, &
          'Inconsistency in the mask. `this` == out .neqv. `next` == ocean')
      endif

      angle_join_min = 360.d0
      do jgy = igy-1, igy+1
      do jgx = igx-1, igx+1
        if( jgx == igx .and. jgy == igy ) cycle

        if( reach(jgx,jgy) /= REACH__RIVERMOUTH ) cycle

        selectcase( fdr(jgx,jgy) )
        case( 1_1:, &
              FDR__RIVERMOUTH, &
              FDR__INLAND )

          if( fdr(jgx,jgy) > 0_1 )then
            call get_nextxy(jgx, jgy, fdr(jgx,jgy), gxx, gyy)

            if( gxx == igx .and. gyy == igy )then
              cycle
            elseif( gxx <= 0 )then
              call errend(ERROR_CODE__CONDITION, 'Downstream is ocean although fdr > 0')
            endif
          endif

          ! Angle of flwdir from (igx,igy) to (jgx,jgy)
          angle_in = get_angle_fdr(get_fdr(igx, igy, jgx, jgy))

          ! Calc. angle of flwdir of the target grid (jgx,jgy)
          !   angle_target := (theta1 + theta2) / 2
          !   theta1 := mean angle of the inflow to (jgx,jgy)
          !   theta2 := angle of outflow from (jgx,jgy)
          n = 0
          angle_target = 0.d0
          do kgy = jgy-1, jgy+1
          do kgx = jgx-1, jgx+1
            if( fdr(kgx,kgy) <= 0_1 ) cycle
            call get_nextxy(kgx, kgy, fdr(kgx,kgy), gxx, gyy)
            if( gxx /= jgx .or. gyy /= jgy ) cycle
            call add(n)
            call add(angle_target, get_angle_fdr(fdr(kgx,kgy)))
          enddo
          enddo
          if( n == 0 ) cycle

          call div(angle_target, n)

          if( fdr(jgx,jgy) > 0_1 )then
            angle_target = (angle_target + get_angle_fdr(fdr(jgx,jgy))) / 2
          endif
        case( FDR__MISS )
          cycle
        case default
          call errend(ERROR_CODE__VALUE, 'fdr == '//str(fdr(jgx,jgy)))
        endselect

        angle_join = londiff_deg(angle_in, angle_target)
        if( angle_join < angle_join_min )then
          angle_join_min = angle_join
          gx_next = jgx
          gy_next = jgy
        endif

        call logmsg(sgxy(jgx,jgy)//' isc '//str(isc(jgx,jgy),1)//&
          ' angle in '//str(angle_in,'f6.2')//' target '//str(angle_target,'f6.2')//&
          ' join '//str(angle_join,'f6.2'), opt='+x2')
      enddo  ! jgx
      enddo  ! jgy

      if( angle_join_min == 360.d0 )then
        call logwrn(ERROR_CODE__CONDITION, &
          'Downstream grid was not obtained. Set to inland outlet.')
        fdr(igx,igy) = FDR__INLAND
      else
        fdr(igx,igy) = get_fdr(igx, igy, gx_next, gy_next)
      endif
    !-----------------------------------------------------------
    ! Case: ERROR (Undef)
    case( FDR__UNDEF )
      call errend(ERROR_CODE__VALUE, 'fdr == UNDEF')
    !-----------------------------------------------------------
    ! Case: ERROR
    case default
      call errend(ERROR_CODE__VALUE, 'fdr == '//str(fdr(igx,igy)))
    endselect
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
      ' isc='//str(isc(igx,igy))//' rel='//str(rel(igx,igy)))
  endif

  i = all_sources_reach_outlet(fdr, STDERR)
  if( i /= 0 )then
    call errend(ERROR_CODE__CONDITION, 'Error('//str(i)//&
      ') There is a source that does not reach any outlet.')
  endif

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
  deallocate(rel)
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
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end subroutine fitFlwDirToRiverNetwork__network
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

  !do iMesh = is, ie, chdir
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
!        '\nchdir: '//str(chdir)//&
        '\nisct x: '//str(isct%gx,DGT_GXY)//&
        '\n     y: '//str(isct%gy,DGT_GXY), &
        MODNAM, PRCNAM)
      endif
    endif

!if( lst_gx(nMesh) == gx1 .and. lst_gy(nMesh) == gy1 .or. &
!    lst_gx(nMesh) == gx2 .and. lst_gy(nMesh) == gy2 )then
!  call logmsg('ch '//str(jCh)//&
!    ' update_list_isct ('//str((/lst_gx(nMesh),lst_gy(nMesh)/),',')//')')
!endif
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
    if( abs(lst_gx(iMesh+1) - lst_gx(iMesh)) > 1 .or. &
        abs(lst_gy(iMesh+1) - lst_gy(iMesh)) > 1 )then
      call errend(ERROR_CODE__CONDITION, &
        'mesh#'//str(iMesh)//' ('//str((/lst_gx(iMesh),lst_gy(iMesh)/),',')//')'//&
      '\nmesh#'//str(iMesh+1)//' ('//str((/lst_gx(iMesh+1),lst_gy(iMesh+1)/),',')//')')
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
