module mod_make_model_data
  use lib_const
  use lib_base
  use lib_log
  use lib_util
  use lib_array
  use lib_math
  use lib_io
  use c1_const
  use c1_util
  use c2_nlni_const, only: &
    DGT_WSCODE
  use c2_strnk_const, only: &
    DGT_NWKID
  use c2_strnk_type, only: &
    cmn_meshisct_, &
    cmn_node_    , &
    cmn_channel_ , &
    cmn_watsys_  , &
    cmn_nwknode_ , &
    cmn_network_
  implicit none
  private
  !-------------------------------------------------------------
  ! Public procedures
  !-------------------------------------------------------------
  public :: convBin2RRI
  public :: makeModelNetworkData
  public :: calcMeshIntersections
  public :: makeModelCrossSectionData
  !-------------------------------------------------------------
  ! Private module variables
  !-------------------------------------------------------------
  character(CLEN_PROC), parameter :: MODNAM = 'mod_make_model_data'

  type, extends(cmn_meshisct_) :: meshisct_
  end type

  type, extends(cmn_node_) :: node_
    logical :: is_outlet
  end type

  type edge_
    real(8) :: pos
    logical :: is_outlet
    real(8) :: lon, lat
    real(8) :: downleng
  end type

  type bank_
    real(8) :: lon1, lat1, lon2, lat2
    type(meshisct_) :: meshisct
  end type

  type segment_
    real(8) :: plon(4), plat(4)  ! surface, anti-clockwise
    type(bank_) :: bank(2)  ! 1:left, 2:right
    type(meshisct_) :: meshisct
  end type

  type section_
    integer :: nPart
    integer, pointer :: jPt(:)
    real(8), pointer :: pos0(:), pos1(:)
    integer :: n
    real(8), pointer :: lon(:), lat(:)  !(n)
    type(edge_) :: edge(2)
    real(8) :: leng
  end type

  type, extends(cmn_channel_) ::  channel_
    logical :: is_valid
    type(node_), pointer :: node(:)  !(2)
    integer :: nSec
    type(section_), pointer :: section(:)  !(nSec)
    type(segment_), pointer :: segment(:)  !(n-1)
    type(meshisct_) :: meshisct
    real(8), pointer :: eleng(:)  !(n)
  end type

  type, extends(cmn_watsys_) :: watsys_
  end type

  type, extends(cmn_nwknode_) :: nwknode_
  end type

  type, extends(cmn_network_) :: network_
    type(watsys_), pointer :: wsys(:)
    type(channel_), pointer :: channel(:)
    type(nwknode_), pointer :: node(:)
  end type
  !-------------------------------------------------------------
  ! Private module variables
  !-------------------------------------------------------------
  real(8), parameter :: RATIO_CUT_TAIL = 0.1d0
  real(8), parameter :: LENG_CUT_MIN = 1.d2  ! [m]
  real(8), parameter :: THRESH_RATIO_CUT = 0.5d0
  real(8), parameter :: RATIO_EFFECTIVE_LENG = 0.5d0

  logical :: debug = .false.
  !-------------------------------------------------------------
contains
!
!
!
!
!
!===============================================================
!
!===============================================================
subroutine makeModelNetworkData(&
  productName, leng_standard, id &
)
  use c2_strnk_io, only: &
    get_f_lst_networks_channel
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'makeModelNetworkData'
  character(*), intent(in) :: productName
  real(8)     , intent(in) :: leng_standard  ! [m]
  character(*), intent(in) :: id

  character(DGT_NWKID) :: id_
  integer :: nNwk, jNwk
  character(CLEN_PATH) :: f
  character :: c_
  integer :: un

  call logbgn(PRCNAM, MODNAM)
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  if( id == '' )then
    f = get_f_lst_networks_channel()
    call logmsg('Reading '//dataPath(f))
    open(newunit=un, file=f, status='old')
    read(un,*) c_, nNwk
    read(un,*)
    do jNwk = 1, nNwk
      read(un,*) c_, id_
      call core(id_)
    enddo  ! jNwk/
    close(un)
  else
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
  call makeModelNetworkData__core(&
    productName, leng_standard, id &
  )
end subroutine core
!---------------------------------------------------------------
end subroutine makeModelNetworkData
!===============================================================
!
!===============================================================
subroutine makeModelNetworkData__core(&
  productName, leng_standard, id &
)
  use c2_strnk_const
  use c2_strnk_io, only: &
    read_network         , &
    read_network_meshisct, &
    get_f_network_channel
  use c2_strnk_util, only: &
    clear_cmn_network
  use c3_joint_io, only: &
    get_f_model_network_centerline
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'makeModelNetworkData__core'
  character(*), intent(in) :: productName
  real(8)     , intent(in) :: leng_standard  ! [m]
  character(*), intent(in) :: id

  type(cmn_network_) :: cmnnwk
  type(network_) :: nwk
  type(channel_), pointer :: ch
  type(section_), pointer :: sec
  integer :: iSec_start, iSec_end, iSec
  real(8) :: leng
  real(8) :: leng_section
  real(8) :: leng_acc, leng_acc_prev, leng_acc_norm, leng_acc_norm_prev
  real(8) :: pos
  real(8) :: pos1_prev
  real(8) :: downleng
  real(8) :: lon, lat
  integer :: jCh
  integer :: iCh
  integer :: jPt, jPt0
  integer :: jNode
  integer :: iPart
  logical :: is_ok
  integer :: info

  character(CLEN_PATH) :: f
  integer :: un

  real(8), parameter :: LENG_NEXT_LLIM = 1d-8
  real(8), parameter :: THRESH_DIST_BTW_POINTS = 1.d-3

  !logical :: debug_this

  call logbgn(PRCNAM, MODNAM, '-p')
  !-------------------------------------------------------------
  ! Load network and intersection data
  !-------------------------------------------------------------
  call logent('Loading network and intersection data')

  ! Load network data
  !-------------------------------------------------------------
  allocate(character(1) :: cmnnwk%id)
  cmnnwk%id = id

  call read_network(cmnnwk, info)
  if( info /= 0 )then
    call logret(PRCNAM, MODNAM)
    call clear_cmn_network(cmnnwk)
    return
  endif

  call copy_network_cmn2local(cmnnwk, nwk)

  ! Check if outlet exists
  !-------------------------------------------------------------
  is_ok = .false.
  do jCh = 1, nwk%nCh
    ch => nwk%channel(jCh)
    if( any(ch%node(:)%typ == NODETYPE_NEW__OUT) )then
      is_ok = .true.
      exit
    endif
  enddo  ! jCh/

  if( .not. is_ok )then
    call logmsg('Outlet was not found. Model network is not generated.')
    call logret(PRCNAM, MODNAM)
    return
  endif

  call logext()
  !-------------------------------------------------------------
  ! Remove the points that are very close to the neighbour
  !-------------------------------------------------------------
  call logent('Removing points that are very close to the neighbour')

  do jCh = 1, nwk%nCh
    ch => nwk%channel(jCh)
    ch%is_valid = .true.

    ch%leng = 0.d0
    do jPt = 1, ch%n-1
      call add(ch%leng, dist_earth(ch%lon(jPt), ch%lat(jPt), ch%lon(jPt+1), ch%lat(jPt+1)))
    enddo

    if( ch%leng < THRESH_DIST_BTW_POINTS )then
      !call erradd('ch%leng < THRESH (ch #'//str(jCh)//')')
      !do jPt = 1, ch%n-1
      !  leng = dist_earth(ch%lon(jPt), ch%lat(jPt), ch%lon(jPt+1), ch%lat(jPt+1))
      !  call errapd(str(jPt,dgt(ch%n))//' '//slonlat(ch%lon(jPt),ch%lat(jPt))//' - '//&
      !    slonlat(ch%lon(jPt+1),ch%lat(jPt+1))//' '//str(leng))
      !enddo
      !call errend('')

      ch%is_valid = .false.
      cycle
    endif

    jPt = 1
    do while( jPt < ch%n )
      leng = dist_earth(ch%lon(jPt), ch%lat(jPt), ch%lon(jPt+1), ch%lat(jPt+1))

      if( leng < THRESH_DIST_BTW_POINTS )then
        jPt0 = jPt  ! remove point #jPt
        if( jPt == 1 ) jPt0 = 2  ! remove point #2

        call logmsg('ch #'//str(jCh)//' leng='//str(leng)//&
          '. pt #'//str(jPt0)//' was removed')

        ch%lon(jPt0:ch%n-1) = ch%lon(jPt0+1:ch%n)
        ch%lat(jPt0:ch%n-1) = ch%lat(jPt0+1:ch%n)
        call add(ch%n, -1)
      else
        call add(jPt)
      endif
    enddo  ! jPt/

    if( ch%n < size(ch%lon) )then
      call realloc(ch%lon, ch%n, clear=.false.)
      call realloc(ch%lat, ch%n, clear=.false.)
    endif

    allocate(ch%eleng(ch%n-1))
    do jPt = 1, ch%n-1
      ch%eleng(jPt) = dist_earth(ch%lon(jPt), ch%lat(jPt), ch%lon(jPt+1), ch%lat(jPt+1))
    enddo
    ch%leng = sum(ch%eleng)
  enddo  ! jCh/

  call logext()
  !-------------------------------------------------------------
  ! Divide channels
  !-------------------------------------------------------------
  call logent('Dividing channels into specified length')

  do jCh = 1, nwk%nCh
    ch => nwk%channel(jCh)
    if( .not. ch%is_valid ) cycle

    ch%nSec = nint(ch%leng / leng_standard)
    leng_section = ch%leng / ch%nSec
    call logmsg('ch#'//str(jCh)//' points '//str(ch%n)//' sections '//str(ch%nSec)//&
      ' leng '//str(leng_section)//' ('//str(leng_section/leng_standard*1d2,'f6.2')//' %)')
    call setlog('+x2')
    !-----------------------------------------------------------
    ! Determine dividing points
    !-----------------------------------------------------------
    call logent('Determining dividing points')

    allocate(ch%section(ch%nSec))
    do iSec = 1, ch%nSec
      sec => ch%section(iSec)
      sec%nPart = 0
      allocate(sec%jPt(4))
      allocate(sec%pos0(4))
      allocate(sec%pos1(4))
    enddo  ! iSec

    leng_acc = 0.d0
    leng_acc_norm = 0.d0
    do jPt = 1, ch%n-1
      leng_acc_prev = leng_acc
      call add(leng_acc, ch%eleng(jPt))
      leng_acc_norm_prev = leng_acc_norm
      leng_acc_norm = leng_acc / leng_section
      iSec_start = floor(leng_acc_norm_prev) + 1
      iSec_end = ceiling(leng_acc_norm)
      !call logmsg('p#'//str(jPt,dgt(ch%n-1))//' '//str(leng_acc_norm,'f7.2')//&
      !  ' sec#'//str(iSec_start,dgt(ch%nSec))//'-'//str(iSec_end,dgt(ch%nSec)))

      pos1_prev = 0.d0
      do iSec = iSec_start, iSec_end
        sec => ch%section(iSec)
        if( sec%nPart == size(sec%jPt) )then
          call realloc(sec%jPt, sec%nPart*2, clear=.false.)
          call realloc(sec%pos0, sec%nPart*2, clear=.false.)
          call realloc(sec%pos1, sec%nPart*2, clear=.false.)
        endif
        call add(sec%nPart)
        sec%jPt(sec%nPart) = jPt
        if( pos1_prev == 1.d0 )then
          sec%pos0(sec%nPart) = 0.d0
        else
          sec%pos0(sec%nPart) = pos1_prev
        endif
        
        sec%pos1(sec%nPart) = min((leng_section*iSec - leng_acc_prev) / ch%eleng(jPt), 1.d0)
        if( jPt == ch%n-1 ) sec%pos1(sec%nPart) = 1.d0
        !call logmsg('  sec#'//str(iSec,dgt(ch%nSec))//' pos '//&
        !  str((/sec%pos0(sec%nPart),sec%pos1(sec%nPart)/),'f5.3',' - '))

        pos1_prev = sec%pos1(sec%nPart)
      enddo  ! iSec
    enddo  ! jPt

    call logext()
    !-----------------------------------------------------------
    ! Remove tiny divisions
    !-----------------------------------------------------------
    call logent('Removing tiny divisions')

    do iSec = 1, ch%nSec-1
      sec => ch%section(iSec)
      if( sec%pos1(sec%nPart) == 1.d0 ) cycle

      jPt = sec%jPt(sec%nPart)
      lon = ch%lon(jPt+1)*sec%pos1(sec%nPart) + ch%lon(jPt)*(1.d0-sec%pos1(sec%nPart))
      lat = ch%lat(jPt+1)*sec%pos1(sec%nPart) + ch%lat(jPt)*(1.d0-sec%pos1(sec%nPart))
      if( dist_earth(lon, lat, ch%lon(jPt+1), ch%lat(jPt+1)) < leng_standard*1d-2 )then
        call logmsg('sec#'//str(iSec)//' pos1 '//str(sec%pos1(sec%nPart))//' -> 1.0')
        sec%pos1(sec%nPart) = 1.d0

        sec => ch%section(iSec+1)
        call add(sec%nPart, -1)
        sec%jPt(:sec%nPart) = sec%jPt(2:sec%nPart+1)
        sec%pos0(:sec%nPart) = sec%pos0(2:sec%nPart+1)
        sec%pos1(:sec%nPart) = sec%pos1(2:sec%nPart+1)
      endif
    enddo  ! iSec

    call logext()
    !-----------------------------------------------------------
    ! Calc. coords.
    !-----------------------------------------------------------
    call logent('Calculating coords.')

    do iSec = 1, ch%nSec
      sec => ch%section(iSec)
      call realloc(sec%jPt, sec%nPart, clear=.false.)
      call realloc(sec%pos0, sec%nPart, clear=.false.)
      call realloc(sec%pos1, sec%nPart, clear=.false.)

      sec%n = sec%nPart + 1
      allocate(sec%lon(sec%n))
      allocate(sec%lat(sec%n))
      do iPart = 1, sec%nPart
        jPt = sec%jPt(iPart)
        pos = sec%pos0(iPart)
        sec%lon(iPart) = ch%lon(jPt+1)*pos + ch%lon(jPt)*(1.d0-pos)
        sec%lat(iPart) = ch%lat(jPt+1)*pos + ch%lat(jPt)*(1.d0-pos)
      enddo
      jPt = sec%jPt(sec%nPart)
      pos = sec%pos1(sec%nPart)
      sec%lon(sec%n) = ch%lon(jPt+1)*pos + ch%lon(jPt)*(1.d0-pos)
      sec%lat(sec%n) = ch%lat(jPt+1)*pos + ch%lat(jPt)*(1.d0-pos)

      sec%edge(1)%lon = sec%lon(1)
      sec%edge(1)%lat = sec%lat(1)
      sec%edge(2)%lon = sec%lon(sec%n)
      sec%edge(2)%lat = sec%lat(sec%n)

      sec%leng = 0.d0
      do jPt = 1, sec%n-1
        call add(sec%leng, dist_earth(sec%lon(jPt), sec%lat(jPt), sec%lon(jPt+1), sec%lat(jPt+1)))
      enddo

      call logmsg('sec#'//str(iSec,dgt(ch%nSec))//&
        ' segment#'//str(sec%jPt(1),dgt(ch%n))//' '//str(sec%pos0(1),'f5.3')//&
        ' - #'//str(sec%jPt(sec%nPart),dgt(ch%n))//' '//str(sec%pos1(sec%nPart),'f5.3')//&
        ' leng '//str(sec%leng)//' ('//str((sec%leng/leng_section-1.d0)*1d2,'f6.2')//' %)')
    enddo  ! iSec

    do jNode = 1, 2
      iSec = jNode2jPt(jNode, ch%nSec)
      sec => ch%section(iSec)
      if( sec%edge(jNode)%lon /= ch%node(jNode)%lon .or. &
          sec%edge(jNode)%lat /= ch%node(jNode)%lat )then
        call errend(ERROR_CODE__CONDITION, 'Coords. of edge and node mismatch.')
      endif
    enddo  ! jNode

    call logext()
    !-----------------------------------------------------------
    ! Calc. distance to outlet
    !-----------------------------------------------------------
    downleng = ch%node(2)%downleng

    do iSec = ch%nSec, 1, -1
      sec => ch%section(iSec)

      sec%edge(2)%downleng = downleng

      call add(downleng, sec%leng)

      sec%edge(1)%downleng = downleng
    enddo
    sec => ch%section(1)
    sec%edge(1)%downleng = ch%node(1)%downleng
    !-----------------------------------------------------------
    ! Determine whether edges are outlet or not
    !-----------------------------------------------------------
    do iSec = 1, ch%nSec
      ch%section(iSec)%edge(:)%is_outlet = .false.
    enddo
    ch%section(1)%edge(1)%is_outlet = ch%node(1)%typ == NODETYPE_NEW__OUT
    ch%section(ch%nSec)%edge(2)%is_outlet = ch%node(2)%typ == NODETYPE_NEW__OUT
    !-----------------------------------------------------------
    call setlog('-x2')
  enddo  ! jCh

  call logmsg('Sections: '//str(sum(nwk%channel(:)%nSec)))
  call logmsg('Mean section length: '//str(sum(nwk%channel(:)%leng)/sum(nwk%channel(:)%nSec)))

  call logext()
  !-------------------------------------------------------------
  ! Output
  !-------------------------------------------------------------
  f = get_f_model_network_centerline(productName, nwk%id)
  call logmsg('Writing '//dataPath(f))
  call mkdir(dirname(f))
  open(newunit=un, file=f, status='replace')

  write(un,"(a)") 'channels '//str(sum(nwk%channel(:)%nSec))

  iCh = 0
  do jCh = 1, nwk%nCh
    ch => nwk%channel(jCh)

    if( .not. ch%is_valid ) cycle

    do iSec = 1, ch%nSec
      sec => ch%section(iSec)
      call add(iCh)

      write(un,"(a)") 'channel '//str(iCh)
      write(un,"(a)") '  index_original '//str(jCh)
      write(un,"(a)") '  node_outlet '//str(sec%edge(:)%is_outlet)
      write(un,"(a)") '  distToMouth '//str(sec%edge(:)%downleng,'f10.2')
      write(un,"(a)") '  points '//str(sec%n)
      write(un,"(a)") '  lon '//str(sec%lon,'f12.7')
      write(un,"(a)") '  lat '//str(sec%lat,'f12.7')
    enddo  ! iSec/
  enddo  ! jCh/

  close(un)
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end subroutine makeModelNetworkData__core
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
subroutine calcMeshIntersections(&
  modelNetworkName, crossSectionName, meshType, resl, id &
)
  use c3_joint_const, only: &
    MESHTYPE__JFLW
  use c3_jflw_const, only: &
    jflw_set_resolution
  use c2_strnk_io, only: &
    get_f_lst_networks_channel
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'calcMeshIntersections'
  character(*), intent(in) :: modelNetworkName
  character(*), intent(in) :: crossSectionName
  character(*), intent(in) :: meshType
  character(*), intent(in) :: resl
  character(*), intent(in) :: id

  character(DGT_NWKID) :: id_
  integer :: nNwk, jNwk
  character(CLEN_PATH) :: f
  character :: c_
  integer :: un

  call logbgn(PRCNAM, MODNAM)
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  selectcase( meshType )
  case( MESHTYPE__JFLW )
    call jflw_set_resolution(resl)
  case default
    call errend(ERROR_CODE__VALUE, 'meshType == '//str(meshType))
  endselect
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  if( id == '' )then
    f = get_f_lst_networks_channel()
    call logmsg('Reading '//dataPath(f))
    open(newunit=un, file=f, status='old')
    read(un,*) c_, nNwk
    read(un,*)
    do jNwk = 1, nNwk
      read(un,*) c_, id_
      call core(id_)
    enddo  ! jNwk/
    close(un)
  else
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
  call calcMeshIntersections__core(&
    modelNetworkName, crossSectionName, meshType, resl, id &
  )
end subroutine core
!---------------------------------------------------------------
end subroutine calcMeshIntersections
!===============================================================
!
!===============================================================
subroutine calcMeshIntersections__core(&
  modelNetworkName, crossSectionName, meshType, resl, id &
)
  use c1_grid, only: &
    apprx_isct_with_parallel
  use c2_strnk_const
  use c2_strnk_io, only: &
    read_network_mesh_domain
  use c2_jflw_const
  use c2_jflw_grid, only: &
    gxs_of_lon, &
    gxe_of_lon, &
    gys_of_lat, &
    gye_of_lat, &
    west_of_gx, &
    east_of_gx, &
    south_of_gy, &
    north_of_gy
  use c3_joint_geometry, only: &
    calc_segment_mesh_intersection
  use c3_joint_io, only: &
    get_f_model_network_centerline, &
    get_f_model_network_meshisct
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'calcMeshIntersections__core'
  character(*), intent(in) :: modelNetworkName
  character(*), intent(in) :: crossSectionName
  character(*), intent(in) :: meshType
  character(*), intent(in) :: resl
  character(*), intent(in) :: id

  type(network_) :: nwk
  type(channel_), pointer :: ch
  type(segment_), pointer :: seg
  type(bank_), pointer :: bank
  type(meshisct_), pointer :: bmi, smi
  real(8) :: width
  real(8), allocatable :: cellat(:), celara(:)
  integer :: iCell
  real(8), pointer :: frac(:)
  real(8), allocatable :: iarmap(:,:)
  real(8), allocatable :: ifrmap(:,:)
  real(8) :: alon, alat
  real(8) :: rdlon, rdlat, dlon, dlat
  integer :: nx, ny, gxs, gxe, gys, gye, igx, igy
  real(8) :: west, east, south, north
  real(8) :: parea
  integer :: jCh
  integer :: jSeg
  integer :: iBank
  integer :: info
  character(5) :: c

  character(CLEN_PATH) :: f
  integer :: un
  character(1) :: c_

  logical :: debug_this
  integer :: jCh_debug = 0
  integer :: jSeg_debug = 0

  call logbgn(PRCNAM, MODNAM, '-p')
  !-------------------------------------------------------------
  ! Load input data
  !-------------------------------------------------------------
  call logent('Loading input data')

  allocate(character(1) :: nwk%id)
  nwk%id = id

  call read_network_mesh_domain(&
    resl, id, &
    nx, ny, gxs, gxe, gys, gye, &
    west, east, south, north, &
    echo=.true. &
  )

  f = get_f_model_network_centerline(modelNetworkName, nwk%id)
  call logmsg('Reading '//dataPath(f))
  open(newunit=un, file=f, status='old')

  ! Section are handled as channels
  read(un,*) c_, nwk%nCh
  allocate(nwk%channel(nwk%nCh))

  do jCh = 1, nwk%nCh
    ch => nwk%channel(jCh)
    allocate(ch%node(2))

    read(un,*) ! index
    read(un,*) ! index_original
    read(un,*) c_, ch%node(:)%is_outlet
    read(un,*) ! distToMouth
    read(un,*) c_, ch%n
    allocate(ch%lon(ch%n))
    allocate(ch%lat(ch%n))
    read(un,*) c_, ch%lon(:)
    read(un,*) c_, ch%lat(:)

    ch%node(1)%lon = ch%lon(1)
    ch%node(1)%lat = ch%lat(1)
    ch%node(2)%lon = ch%lon(ch%n)
    ch%node(2)%lat = ch%lat(ch%n)

    allocate(ch%segment(ch%n-1))
  enddo  ! jCh

  close(un)

  call logext()
  !-------------------------------------------------------------
  ! Calc. coords. of segments
  !-------------------------------------------------------------
  call logent('Calculating coords. of segments')

  do jCh = 1, nwk%nCh
    ch => nwk%channel(jCh)

    ! TMP
    width = 5.d0

    do jSeg = 1, ch%n-1
      !if( dist_earth(ch%lon(jSeg), ch%lat(jSeg), ch%lon(jSeg+1), ch%lat(jSeg+1)) < 0.1 )then
      !  call logmsg('ch#'//str(jCh)//' sec#'//str(jSeg)//'/'//str(ch%n)//&
      !    ' '//slonlat(ch%lon(jSeg),ch%lat(jSeg))//' - '//slonlat(ch%lon(jSeg+1),ch%lat(jSeg+1)))
      !endif

      alon = ch%lon(jSeg+1) - ch%lon(jSeg)
      alat = ch%lat(jSeg+1) - ch%lat(jSeg)

      call calc_coords_ortho(&
        width/EARTH_R, (ch%lon(jSeg)+ch%lon(jSeg+1))*0.5d0*d2r, &
        alon*d2r, alat*d2r, &
        rdlon, rdlat &
      )
      if( rdlon < 0.d0 )then
        rdlon = -rdlon
        rdlat = -rdlat
      endif
      dlon = rdlon * r2d
      dlat = rdlat * r2d
      !call logmsg('delta: '//slonlat(dlon,dlat))

      if( dlon == 0.d0 )then
        if( alon > 0.d0 )then
          call set_segment_coords(+1, -1, -1, +1)
        else
          call set_segment_coords(-1, +1, +1, -1)
        endif
      elseif( dlat == 0.d0 )then
        if( alat > 0.d0 )then
          call set_segment_coords(-1, +1, +1, -1)
        else
          call set_segment_coords(+1, -1, -1, +1)
        endif
      elseif( dlon > 0.d0 .eqv. dlat > 0.d0 )then
        if( alon > 0.d0 )then
          call set_segment_coords(+1, -1, -1, +1)
        else
          call set_segment_coords(-1, +1, +1, -1)
        endif
      else
        if( alon > 0.d0 )then
          call set_segment_coords(-1, +1, +1, -1)
        else
          call set_segment_coords(+1, -1, -1, +1)
        endif
      endif

    enddo  ! jSeg
  enddo  ! jCh

  call logext()
  !-------------------------------------------------------------
  ! Calc. intersection area of surface and meshes
  !-------------------------------------------------------------
  call logent('Calculating intersections of surface and meshes')

  ! Calc. grid area
  !-------------------------------------------------------------
  allocate(celara(gys:gye))
  allocate(cellat(gys:gye+1))

  do igy = gys, gye
    cellat(igy) = north_of_gy(igy)
  enddo
  cellat(gye+1) = south_of_gy(gye)

  celara(:) = area_earth_rect(cellat(:gye), cellat(gys+1:)) * GRIDSIZE_LON*d2r
  call logmsg('cell area: '//str((/minval(celara),maxval(celara)/),'',' - '))

  deallocate(cellat)

  ! Calc. intersection area
  !-------------------------------------------------------------
  allocate(iarmap(gxs:gxe,gys:gye))
  allocate(ifrmap(gxs:gxe,gys:gye))
  iarmap(:,:) = 0.d0

  do jCh = 1, nwk%nCh
    ch => nwk%channel(jCh)
    !call logmsg('ch#'//str(jCh))

    do jSeg = 1, ch%n-1
      debug_this = debug .and. jCh == jCh_debug .and. jSeg == jSeg_debug

      seg => ch%segment(jSeg)
      smi => seg%meshisct

      if( debug_this )then
        call logmsg('p#'//str(jSeg,dgt(ch%n))//&
          ' '//slonlat(ch%lon(jSeg),ch%lat(jSeg))//' - '//slonlat(ch%lon(jSeg+1),ch%lat(jSeg+1)))
      endif

      call calc_segment_mesh_intersection_area(&
        seg%plon, seg%plat, &
        parea, &
        smi%n, smi%gx, smi%gy, smi%val, &
        debug_this &
      )

      if( debug_this )then
        call logmsg('iarea min: '//str(minval(smi%val))//&
         ' max: '//str(maxval(smi%val))//' sum: '//str(sum(smi%val))//&
          ' rerr: '//str((sum(smi%val)-parea)/parea))
      endif
      !if( minval(lst_area(:nCell)) < -0.d0 )then
      !  call logmsg('iarea min: '//str(minval(lst_area(:nCell)))//&
      !   ' max: '//str(maxval(lst_area(:nCell)))//' sum: '//str(sum(lst_area(:nCell)))//&
      !    ' rerr: '//str((sum(lst_area(:nCell))-parea)/parea))
      !  do iCell = 1, nCell
      !    call logmsg('('//str((/lst_gx(iCell),lst_gy(iCell)/),DGT_GXY,',')//&
      !      ') area '//str(lst_area(iCell)))
      !  enddo
      !endif

      do iCell = 1, smi%n
        if( smi%gx(iCell) < gxs .or. smi%gx(iCell) > gxe .or. &
            smi%gy(iCell) < gys .or. smi%gy(iCell) > gye )then
          call errend(ERROR_CODE__CONDITION, &
            'smi%gx or smi%gy is out of range.')
        endif
        call add(iarmap(smi%gx(iCell),smi%gy(iCell)), smi%val(iCell))
      enddo  ! iCell
    enddo  ! jSeg
  enddo  ! jCh

  close(un)

  do igy = gys, gye
  do igx = gxs, gxe
    ifrmap(igx,igy) = iarmap(igx,igy) / celara(igy)
  enddo  ! igx
  enddo  ! igy
  call logmsg('iarmap min: '//str(minval(iarmap))//' max: '//str(maxval(iarmap)))
  call logmsg('ifrmap min: '//str(minval(ifrmap))//' max: '//str(maxval(ifrmap)))

  call wbin(iarmap, 'tmp/iarmap.bin', replace=.true.)
  call wbin(ifrmap, 'tmp/ifrmap.bin', replace=.true.)

  deallocate(iarmap)

  call logext()
  !-------------------------------------------------------------
  ! Calc. bank-mesh intersections
  !-------------------------------------------------------------
  call logent('Calculating bank-mesh intersections')

  do jCh = 1, nwk%nCh
    ch => nwk%channel(jCh)

    do jSeg = 1, ch%n-1
      seg => ch%segment(jSeg)

      do iBank = 1, 2  ! 1: left, 2: right
        bank => seg%bank(iBank)
        bmi => bank%meshisct

        call calc_segment_mesh_intersection(&
          bank%lon1, bank%lat1, bank%lon2, bank%lat2, &
          bmi%n, bmi%gx, bmi%gy, bmi%val, &
          debug_this, info &
        )
        
        if( info /= 0 )then
          call errend(msg='jCh: '//str(jCh)//' jSeg: '//str(jSeg)//' iBank: '//str(iBank))
        endif
      enddo  ! iBank
    enddo  ! jSeg
  enddo  ! jCh

  call logext()
  !-------------------------------------------------------------
  ! Output
  !-------------------------------------------------------------
  call logent('Outputting')

  nullify(frac)

  ! Text
  !-------------------------------------------------------------
  f = get_f_model_network_meshisct(&
    modelNetworkName, crossSectionName, &
    meshTYpe, resl, id, 'txt' &
  )
  call logmsg('Writing '//dataPath(f))
  call mkdir(dirname(f))
  open(newunit=un, file=f, status='replace')
  write(un,"(a)") 'channels '//str(nwk%nCh)

  do jCh = 1, nwk%nCh
    ch => nwk%channel(jCh)
    write(un,"(a)") 'channel#'//str(jCh)//' segments '//str(ch%n)
    do jSeg = 1, ch%n-1
      seg => ch%segment(jSeg)
      smi => seg%meshisct

      call realloc(frac, max(size(frac), smi%n), clear=.true.)
      do iCell = 1, smi%n
        frac(iCell) = smi%val(iCell) / celara(smi%gy(iCell))
      enddo

      write(un,"(2x,a)") 'plon '//str(seg%plon,'f20.15')
      write(un,"(2x,a)") 'plat '//str(seg%plat,'f20.15')
      write(un,"(2x,a)") 'cells '//str(smi%n)
      write(un,"(4x,a)") 'gx '//str(smi%gx,' ')
      write(un,"(4x,a)") 'gy '//str(smi%gy,' ')
      write(un,"(4x,a)") 'area '//str(smi%val,'es10.3',' ')
      write(un,"(4x,a)") 'frac '//str(frac(:smi%n),'es10.3',' ')

      do iBank = 1, 2
        bank => seg%bank(iBank)
        bmi => bank%meshisct
        if( iBank == 1 )then
          c = 'left'
        else
          c = 'right'
        endif

        write(un,"(2x,a)") 'bank_'//str(c)//' cells '//str(bmi%n)
        write(un,"(4x,a)") 'gx '//str(bmi%gx,' ')
        write(un,"(4x,a)") 'gy '//str(bmi%gy,' ')
        write(un,"(4x,a)") 'leng '//str(bmi%val,'es10.3',' ')
      enddo  ! iBank
    enddo  ! jSeg
  enddo  ! jCh

  close(un)

  ! Json
  !-------------------------------------------------------------
  f = get_f_model_network_meshisct(&
    modelNetworkName, crossSectionName, &
    meshTYpe, resl, id, 'json' &
  )
  call logmsg('Writing '//dataPath(f))
  call mkdir(dirname(f))
  open(newunit=un, file=f, status='replace')
  write(un,"(a)") '['

  do jCh = 1, nwk%nCh
    ch => nwk%channel(jCh)
    write(un,"(2x,a)") '{'
    write(un,"(4x,a)") '"index": '//str(jCh)//','
    write(un,"(4x,a)") '"segments": ['
    do jSeg = 1, ch%n-1
      seg => ch%segment(jSeg)
      smi => seg%meshisct

      call realloc(frac, max(size(frac), smi%n), clear=.true.)
      do iCell = 1, smi%n
        frac(iCell) = smi%val(iCell) / celara(smi%gy(iCell))
      enddo

      write(un,"(6x,a)") '{'
      write(un,"(8x,a)") '"lons": ['//str(seg%plon,'f20.15',', ')//'],'
      write(un,"(8x,a)") '"lats": ['//str(seg%plat,'f20.15',', ')//'],'
      write(un,"(8x,a)") '"gx": ['//str(smi%gx,', ')//'],'
      write(un,"(8x,a)") '"gy": ['//str(smi%gy,', ')//'],'
      write(un,"(8x,a)") '"area": ['//str(smi%val,'es10.3',', ')//'],'
      write(un,"(8x,a)") '"frac": ['//str(frac(:smi%n),'es10.3',', ')//'],'

      write(un,"(8x,a)") '"banks": ['
      do iBank = 1, 2
        bank => seg%bank(iBank)
        bmi => bank%meshisct
        if( iBank == 1 )then
          c = 'left'
        else
          c = 'right'
        endif

        write(un,"(10x,a)") '{'
        write(un,"(12x,a)") '"gx": ['//str(bmi%gx,', ')//'],'
        write(un,"(12x,a)") '"gy": ['//str(bmi%gy,', ')//'],'
        write(un,"(12x,a)") '"leng": ['//str(bmi%val,'es10.3',', ')//']'
        write(un,"(10x,a)") '}'//comma_json(iBank,2)
      enddo  ! iBank
      write(un,"(8x,a)") ']'

      write(un,"(6x,a)") '}'//comma_json(jSeg,ch%n-1)
    enddo  ! jSeg
    write(un,"(4x,a)") ']'
    write(un,"(2x,a)") '}'//comma_json(jCh,nwk%nCh)
  enddo  ! jCh

  write(un,"(a)") ']'
  close(un)


  call realloc(frac, 0)

  call logext()
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  deallocate(celara)
  deallocate(nwk%channel)
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
!---------------------------------------------------------------
contains
!---------------------------------------------------------------
subroutine set_segment_coords(s1, s2, s3, s4)
  implicit none
  integer, intent(in) :: s1, s2, s3, s4

  type(segment_), pointer :: seg

  seg => ch%segment(jSeg)

  ! Surface, anti-clockwise
  seg%plon(1) = ch%lon(jSeg) + dlon * s1
  seg%plat(1) = ch%lat(jSeg) + dlat * s1
  seg%plon(2) = ch%lon(jSeg) + dlon * s2
  seg%plat(2) = ch%lat(jSeg) + dlat * s2
  seg%plon(3) = ch%lon(jSeg+1) + dlon * s3
  seg%plat(3) = ch%lat(jSeg+1) + dlat * s3
  seg%plon(4) = ch%lon(jSeg+1) + dlon * s4
  seg%plat(4) = ch%lat(jSeg+1) + dlat * s4

  ! Left bank, up to down
  seg%bank(1)%lon1 = seg%plon(1)
  seg%bank(1)%lat1 = seg%plat(1)
  seg%bank(1)%lon2 = seg%plon(4)
  seg%bank(1)%lat2 = seg%plat(4)

  ! Right bank, up to down
  seg%bank(2)%lon1 = seg%plon(2)
  seg%bank(2)%lat1 = seg%plat(2)
  seg%bank(2)%lon2 = seg%plon(3)
  seg%bank(2)%lat2 = seg%plat(3)
end subroutine set_segment_coords
!---------------------------------------------------------------
end subroutine calcMeshIntersections__core
!===============================================================
!
!===============================================================
subroutine calc_segment_mesh_intersection_area(&
  lon, lat, &
  tarea, &
  k, lst_gx, lst_gy, lst_area, &
  debug_this &
)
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
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'calc_segment_mesh_intersection_area'
  real(8), intent(in) :: lon(:), lat(:)  ! [deg]
  real(8), intent(out) :: tarea
  integer, intent(out) :: k
  integer, pointer :: lst_gx(:), lst_gy(:)  ! out
  real(8), pointer :: lst_area(:)  ! out [m2]
  logical, intent(in) :: debug_this

  integer, parameter :: n = 4
  real(8) :: tlon(n), tlat(n)
  real(8) :: ta(n), tb(n), tc(n)
  integer(1) :: ttyp(n)
  integer(1) :: tconvex(n)
  real(8) :: tlontop(n), tlattop(n)
  integer :: tn_pole
  integer(1) :: tpos
  real(8) :: twest, teast, tsouth, tnorth
  real(8) :: south, north
  integer :: gxs, gxe, gys, gye, igx, igy
  real(8) :: swest, seast, ssouth, snorth
  real(8) :: sarea
  real(8) :: area
  integer :: i, ii
  integer :: info

  if( size(lon) /= n )then
    call errend(ERROR_CODE__CONDITION, &
      'size(lon) /= '//str(n), &
      MODNAM, PRCNAM)
  endif

  tlon(:) = lon(:) * d2r
  tlat(:) = lat(:) * d2r

  tpos = POLYGON_POSITION_NORMAL
  tn_pole = 0

  twest = minval(tlon)
  teast = maxval(tlon)
  tsouth = rad_90deg
  tnorth = -rad_90deg

  do i = 1, n
    ii = next_cyclic(i, n)

    if( tlon(i) == tlon(ii) )then
      ttyp(i) = ARC_TYPE_MERIDIAN
    else
      ttyp(i) = ARC_TYPE_NORMAL
    endif

    info = calc_coefs_large_arc(&
      tlon(i), tlat(i), tlon(ii), tlat(ii), & ! in
      ta(i), tb(i), tc(i) & ! out
    )
    if( info /= 0 )then
      call errend(mod=MODNAM, prc=PRCNAM)
    endif

    info = calc_lat_range_large_arc(&
      tlon(i), tlat(i), tlon(ii), tlat(ii), & ! in
      ta(i), tb(i), tc(i), & ! in
      south, north, tconvex(i), tlontop(i), tlattop(i) & ! out
    )
    if( info /= 0 )then
      call errend(mod=MODNAM, prc=PRCNAM)
    endif

    if( debug_this )then
      call logmsg(slonlat(tlon(i)*r2d,tlat(i)*r2d)//' - '//slonlat(tlon(ii)*r2d,tlat(ii)*r2d))
      call logmsg('south: '//str(south*r2d)//' north: '//str(north*r2d)//&
        ' convex: '//str(tconvex(i)))
    endif

    tsouth = min(tsouth, south)
    tnorth = max(tnorth, north)
  enddo  ! i

  info = area_sphere_polygon(&
    tlon, tlat, ttyp, tarea &
  )
  call mul(tarea, EARTH_R**2)

  gxs = gxs_of_lon(twest*r2d)
  gxe = gxe_of_lon(teast*r2d)
  gys = gys_of_lat(tnorth*r2d)
  gye = gye_of_lat(tsouth*r2d)

  k = max(size(lst_area), ((gye-gys+1) + (gxe-gxs+1)) * 2)
  call realloc(lst_area, k, clear=.true.)
  call realloc(lst_gx, k, clear=.true.)
  call realloc(lst_gy, k, clear=.true.)

  k = 0
  do igy = gys, gye
    ssouth = south_of_gy(igy)
    snorth = north_of_gy(igy)
    sarea = area_earth_rect(ssouth, snorth) * GRIDSIZE_LON*d2r / EARTH_R**2

    do igx = gxs, gxe
      swest = west_of_gx(igx)
      seast = east_of_gx(igx)

      info = area_sphere_intersection_latlon_polygon(&
        swest*d2r, seast*d2r, ssouth*d2r, snorth*d2r, sarea, &
        tpos, tlon, tlat, ttyp, ta, tb, tc, &
        tn_pole, tconvex, tlontop, tlattop, &
        area &
      )
      if( info /= 0 )then
        call errend(mod=MODNAM, prc=PRCNAM)
      endif
      if( area*EARTH_R**2 < -1.d0 )then
        call logmsg('s: '//sBBox(swest,seast,ssouth,snorth))
      endif

      if( area == 0.d0 ) cycle

      if( k == size(lst_area) )then
        call realloc(lst_area, k*2, clear=.false.)
      endif
      call add(k)
      lst_gx(k) = igx
      lst_gy(k) = igy
      lst_area(k) = area * EARTH_R**2
    enddo  ! igx
  enddo  ! igy

  call realloc(lst_gx, k, clear=.false.)
  call realloc(lst_gy, k, clear=.false.)
  call realloc(lst_area, k, clear=.false.)
end subroutine calc_segment_mesh_intersection_area
!===============================================================
!
!===============================================================


!===============================================================
! Calc. relative coords. of the points C1, C2
! at $dist meter from ($clon,$clat) and the line C1C2 is 
! orthogonal against the line (0,0) - (slon,slat).
! - Unit sphere
! - $clat is not given since it is not necessary
!===============================================================
subroutine calc_coords_ortho(dist, clon, slon, slat, dlon, dlat)
  implicit none
  real(8), intent(in) :: dist  ! [m on the unit ellips]
  real(8), intent(in) :: clon  ! [rad]
  real(8), intent(in) :: slon, slat  ! [rad or deg]
  real(8), intent(out) :: dlon, dlat  ! [rad]

  real(8) :: w, a
  
  w = sqrt(1.d0 - EARTH_E2*sin(clon)**2)

  if( slon == 0.d0 )then
    dlon = dist * w / abs(cos(clon))
    dlat = 0.d0
  elseif( slat == 0.d0 )then
    dlon = 0.d0
    dlat = dist * w**3 / (1-EARTH_E2)
  else
    a = -slon / slat ! = dlat / dlon
    dlon = dist * w / sqrt((a/w)**2 * (1.d0-EARTH_E2) + cos(clon)**2)
    dlat = a * dlon
  endif
end subroutine calc_coords_ortho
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
subroutine makeModelCrossSectionData(&
  name_network, name_crosssection, id_in &
)
  use c2_strnk_io, only: &
    read_network_size         , &
    get_f_network_channel     , &
    get_f_network_crosssection
  use c3_joint_io, only: &
    get_f_model_network_centerline, &
    get_f_model_crosssection
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'makeModelCrossSectionData'
  character(*), intent(in) :: name_network
  character(*), intent(in) :: name_crosssection
  character(*), intent(in) :: id_in

  integer :: nCh, jCh
  integer :: mCh, iCh
  real(8), allocatable :: width_org(:), hight_org(:), depth_org(:), levee_org(:)
  real(8), allocatable :: width(:), hight(:), depth(:), levee(:)

  character(CLEN_PATH) :: f
  integer :: un
  character :: c_

  call logbgn(PRCNAM, MODNAM, '-p -x2')
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  if( id_in == '' )then

    call logret(PRCNAM, MODNAM)
    return
  endif
  !-------------------------------------------------------------
  ! Load cross section data of original channels
  !-------------------------------------------------------------
  call logent('Loading cross section data of original channels')

  f = get_f_network_channel(id_in, 'sbin')
  call read_network_size(f, nCh=nCh)

  allocate(width_org(nCh))
  allocate(hight_org(nCh))
  allocate(depth_org(nCh))
  allocate(levee_org(nCh))

  f = get_f_network_crosssection(name_crosssection, 'width', id_in)
  call rbin(width_org, f)

  f = get_f_network_crosssection(name_crosssection, 'height', id_in)
  call rbin(hight_org, f)

  f = get_f_network_crosssection(name_crosssection, 'depth', id_in)
  call rbin(depth_org, f)

  f = get_f_network_crosssection(name_crosssection, 'levee', id_in)
  call rbin(levee_org, f)

  call logext()
  !-------------------------------------------------------------
  ! Make river cross section data of model channels
  !-------------------------------------------------------------
  call logent('Making river cross section data of model channels')

  f = get_f_model_network_centerline(name_network, id_in)
  open(newunit=un, file=f, status='old')
  read(un,*) c_, mCh

  allocate(width(mCh))
  allocate(hight(mCh))
  allocate(depth(mCh))
  allocate(levee(mCh))

  do iCh = 1, mCh
    read(un,*)   ! index
    read(un,*) c_, jCh
    read(un,*)   ! is_outlet
    read(un,*)   ! downleng
    read(un,*)   ! nPt
    read(un,*)   ! lon
    read(un,*)   ! lat

    width(iCh) = width_org(jCh)
    hight(iCh) = hight_org(jCh)
    depth(iCh) = depth_org(jCh)
    levee(iCh) = levee_org(jCh)
  enddo  ! jCh/

  close(un)

  call logext()
  !-------------------------------------------------------------
  ! Output
  !-------------------------------------------------------------
  call logent('Saving')

  f = get_f_model_crosssection(name_network, name_crosssection, 'width', id_in)
  call logmsg('Writing '//dataPath(f))
  call wbin(width, f, replace=.true.)

  f = get_f_model_crosssection(name_network, name_crosssection, 'height', id_in)
  call logmsg('Writing '//dataPath(f))
  call wbin(hight, f, replace=.true.)

  f = get_f_model_crosssection(name_network, name_crosssection, 'depth', id_in)
  call logmsg('Writing '//dataPath(f))
  call wbin(depth, f, replace=.true.)

  f = get_f_model_crosssection(name_network, name_crosssection, 'levee', id_in)
  call logmsg('Writing '//dataPath(f))
  call wbin(levee, f, replace=.true.)
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end subroutine makeModelCrossSectionData  
!===============================================================
!
!===============================================================
!
!
!
!
!
!
!
!
!
!
!===============================================================
!
!===============================================================
subroutine read_channels_model(f, nCh, channel)
  implicit none
  character(CLEN_PATH), parameter :: PRCNAM = 'read_channels_model'
  character(*), intent(in) :: f
  integer :: nCh
  type(channel_), pointer :: channel(:)  !(nCh)

  type(channel_), pointer :: ch
  integer :: jCh

  integer :: un
  character :: c_

  call logbgn(PRCNAM, MODNAM, '-p -x2')
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  open(newunit=un, file=f, status='old')

  read(un,*) c_, nCh

  allocate(channel(nCh))

  do jCh = 1, nCh
    ch => channel(jCh)

    read(un,*) 

    read(un,*) ch%node(:)%is_outlet

    read(un,*) ch%n
    allocate(ch%lon(ch%n))
    allocate(ch%lat(ch%n))
    read(un,*) ch%lon
    read(un,*) ch%lat
  enddo  ! jCh/

  close(un)
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end subroutine read_channels_model
!===============================================================
!
!===============================================================
subroutine copy_network_cmn2local(cmn, nwk)
  implicit none
  type(cmn_network_), intent(in) :: cmn
  type(network_), intent(out) :: nwk

  type(cmn_watsys_), pointer :: cwsys
  type(cmn_channel_), pointer :: cch
  type(cmn_node_), pointer :: cnode
  type(watsys_), pointer :: wsys
  type(channel_), pointer :: ch
  type(node_), pointer :: node
  integer :: jWsys
  integer :: jCh
  integer :: jNode

  allocate(character(1) :: nwk%id)
  nwk%id = cmn%id

  nwk%nWsys = cmn%nWsys
  allocate(nwk%wsys(nwk%nWsys))
  do jWsys = 1, nwk%nWsys
    cwsys => cmn%wsys_(jWsys)
    wsys => nwk%wsys(jWsys)

    allocate(character(1) :: wsys%wsCode)
    wsys%wsCode = cwsys%wsCode

    wsys%leng = cwsys%leng
  enddo  ! jWsys/

  nwk%nCh = cmn%nCh
  allocate(nwk%channel(nwk%nCh))
  do jCh = 1, nwk%nCh
    cch => cmn%channel_(jCh)
    ch => nwk%channel(jCh)

    allocate(character(1) :: ch%wsCode)
    allocate(character(1) :: ch%rvCode)
    allocate(character(1) :: ch%rvName)
    ch%wsCode = cch%wsCode
    ch%rvCode = cch%rvCode
    ch%rvName = cch%rvName

    ch%n = cch%n
    allocate(ch%lon(ch%n))
    allocate(ch%lat(ch%n))
    ch%lon(:) = cch%lon(:)
    ch%lat(:) = cch%lat(:)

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
!
!
!
!
!
!===============================================================
!
!===============================================================
subroutine convBin2RRI(&
  catmType, resl, id, var, overwrite &
)
  use c3_joint_const
  use c3_jflw_const, &
    jflw_set_resolution => set_resolution
  use c3_jflw_util, only: &
    jflw_get_id_range
  use c3_jflw_io, only: &
    jflw_strid                      , &
    jflw_read_basin_domain_from_each, &
    jflw_get_f_map_basin
  use c3_rri_const
  use c3_rri_io, only: &
    rri_get_f_data
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'convBin2RRI'
  character(*), intent(in) :: catmType
  character(*), intent(in) :: resl
  character(*), intent(in) :: id
  character(*), intent(in) :: var
  logical, intent(in) :: overwrite

  character(len_trim(var)) :: var_main, var_opt
  integer(1), pointer :: dati1(:,:)
  integer(4), pointer :: dati4(:,:)
  real(4)   , pointer :: datr4(:,:)
  integer(1) :: missi1
  integer(4) :: missi4
  real(4)    :: missr4
  integer :: nx, ny, gxs, gxe, gys, gye
  real(8) :: west, east, south, north
  logical :: is_done
  character(32) :: id_
  integer :: id_int, idmin_int, idmax_int
  character(CLEN_PATH) :: f, fout
  character(CLEN_KEY) :: dtype

  call logbgn(PRCNAM, MODNAM)
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  if( index(var,'_') == 0 )then
    var_main = var
    var_opt = ''
  else
    var_main = var(:index(var,'_')-1)
    var_opt = var(index(var,'_')+1:)
  endif

  selectcase( var_main )
  case( 'elv' )
    dtype = DTYPE_REAL
    missr4 = JFLW_ELV_MISS
  case( 'dir' )
    dtype = DTYPE_INT1
    missi1 = JFLW_FDR__MISS
  case( 'upg' )
    dtype = DTYPE_INT4
    missi4 = JFLW_UPG_MISS
  case( 'upa' )
    dtype = DTYPE_REAL
    missr4 = JFLW_UPA_MISS
  case default
    call errend(ERROR_CODE__VALUE, 'var_main == '//str(var_main)//&
      '(var == '//str(var)//')')
  endselect

  call jflw_set_resolution(resl)

  nullify(dati1, dati4, datr4)
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  selectcase( catmType )
  !-------------------------------------------------------------
  ! Case: J-FlwDir Basin
  case( CATMTYPE__BASIN )
    if( id == '' )then
      call errend(ERROR_CODE__VALUE, 'Id is missing.')
      
    elseif( index(id, '-') /= 0 )then
      call jflw_get_id_range(id, idmin_int, idmax_int)
      do id_int = idmin_int, idmax_int
        id_ = jflw_strid(id_int)
        call prep_basin(id_, is_done)
        if( is_done ) cycle
        call core()
      enddo

    else
      call prep_basin(id, is_done)
      if( .not. is_done )then
        call core()
      endif
    endif

  !-------------------------------------------------------------
  ! Case: ERROR
  case default

  endselect
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  call realloc(dati1, 0)
  call realloc(dati4, 0)
  call realloc(datr4, 0)
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
!---------------------------------------------------------------
contains
!---------------------------------------------------------------
!
!---------------------------------------------------------------
subroutine prep_basin(id, is_done)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'prep_basin'
  character(*), intent(in) :: id
  logical, intent(out) :: is_done

  call logbgn(PRCNAM, MODNAM, '-p -x2')
  !-------------------------------------------------------------
  fout = rri_get_f_data(catmType, resl, var, id)

  is_done = .not. overwrite .and. file_exists(fout)
  if( is_done )then
    call logmsg('Output file already exists: '//str(fout))
    call logret(PRCNAM, MODNAM)
    return
  endif
  !-------------------------------------------------------------
  call jflw_read_basin_domain_from_each(&
    resl, id, &
    nx, ny, gxs, gxe, gys, gye, &
    west, east, south, north, &
    echo=.true. &
  )

  f = jflw_get_f_map_basin(resl, id, var)
  call logmsg('Reading '//dataPath(f))

  selectcase( dtype )
  case( DTYPE_INT1 )
    call realloc(dati1, (/gxs,gys/), (/gxe,gye/))
    call rbin(dati1, f)
  case( DTYPE_INT4 )
    call realloc(dati4, (/gxs,gys/), (/gxe,gye/))
    call rbin(dati4, f)
  case( DTYPE_REAL )
    call realloc(datr4, (/gxs,gys/), (/gxe,gye/))
    call rbin(datr4, f)
  case default
    call errend(ERROR_CODE__VALUE, 'dtype == '//str(dtype))
  endselect
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end subroutine prep_basin
!---------------------------------------------------------------
!
!---------------------------------------------------------------
subroutine core()
  implicit none

  selectcase( dtype )
  !-------------------------------------------------------------
  ! Case: int1 (fdr)
  case( DTYPE_INT1 )
    call convBin2RRI__core__fdr(&
      fout, overwrite, &
      nx, ny, west, south, JFLW_GRIDSIZE_LON, &
      dati1, missi1 &
    )
  !-------------------------------------------------------------
  ! Case: int4 (upg)
  case( DTYPE_INT4 )
    call convBin2RRI__core__int4(&
      var, fout, overwrite, &
      nx, ny, west, south, JFLW_GRIDSIZE_LON, &
      dati4, missi4 &
    )
  !-------------------------------------------------------------
  ! Case: real (elv, upa)
  case( DTYPE_REAL )
    call convBin2RRI__core__real(&
      var, fout, overwrite, &
      nx, ny, west, south, JFLW_GRIDSIZE_LON, &
      datr4, missr4 &
    )
  !-------------------------------------------------------------
  ! Case: ERROR
  case default
    call errend(ERROR_CODE__VALUE, 'dtype == '//str(dtype))
  endselect
end subroutine core
!---------------------------------------------------------------
!
!---------------------------------------------------------------
end subroutine convBin2RRI
!===============================================================
!
!===============================================================
subroutine convBin2RRI__core__fdr(&
  f, overwrite, &
  nx, ny, west, south, cellsize, &
  dat, miss &
)
  use c3_joint_data, only: &
    conv_fdr_jflw2rri
  use c3_rri_const
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'convBin2RRI__core__fdr'
  character(*), intent(in) :: f
  logical     , intent(in) :: overwrite
  integer     , intent(in) :: nx, ny
  real(8)     , intent(in) :: west, south
  real(8)     , intent(in) :: cellsize
  integer(1)  , intent(in) :: dat(:,:)
  integer(1)  , intent(in) :: miss

  integer(4) :: dat_rri(size(dat,1),size(dat,2))
  integer :: iy
  character(32) :: wfmt_val, wfmt
  integer :: un

  call logbgn(PRCNAM, MODNAM)
  !-------------------------------------------------------------
  if( .not. overwrite .and. file_exists(f) )then
    call logmsg('Exists: '//dataPath(f))
    call logret(PRCNAM, MODNAM)
    return
  endif
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  wfmt_val = RRI_FMT__FDR
  wfmt = '('//str(nx)//'(1x,'//str(wfmt_val)//'))'

  call conv_fdr_jflw2rri(dat, dat_rri)
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  wfmt = '('//str(nx)//'(1x,'//str(RRI_FMT__FDR)//'))'

  call logmsg('Writing '//dataPath(f))
  open(newunit=un, file=f, status='replace')

  write(un,"(a)") 'ncols '//str(nx)
  write(un,"(a)") 'nrows '//str(ny)
  write(un,"(a)") 'xllcorner '//str(west,RRI_FMT__LONLAT)
  write(un,"(a)") 'yllcorner '//str(south,RRI_FMT__LONLAT)
  write(un,"(a)") 'cellsize '//str(cellsize,RRI_FMT__CELLSIZE)
  write(un,"(a,1x,"//str(wfmt_val)//")") 'miss', miss
  do iy = 1, ny
    write(un,wfmt) dat(:,iy)
  enddo

  close(un)
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end subroutine convBin2RRI__core__fdr
!===============================================================
!
!===============================================================
subroutine convBin2RRI__core__int4(&
  var, f, overwrite, &
  nx, ny, west, south, cellsize, &
  dat, miss &
)
  use c3_rri_const
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'convBin2RRI__core__int4'
  character(*), intent(in) :: var
  character(*), intent(in) :: f
  logical     , intent(in) :: overwrite
  integer     , intent(in) :: nx, ny
  real(8)     , intent(in) :: west, south
  real(8)     , intent(in) :: cellsize
  integer(4)  , intent(in) :: dat(:,:)
  integer(4)  , intent(in) :: miss

  integer :: iy
  character(32) :: wfmt_val, wfmt
  integer :: un

  call logbgn(PRCNAM, MODNAM)
  !-------------------------------------------------------------
  if( .not. overwrite .and. file_exists(f) )then
    call logmsg('Exists: '//dataPath(f))
    call logret(PRCNAM, MODNAM)
    return
  endif
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  selectcase( var )
  case( 'upg' )
    wfmt_val = RRI_FMT__UPG
  case default
    call errend(ERROR_CODE__VALUE, 'var == '//str(var))
  endselect

  wfmt = '('//str(nx)//'(1x,'//str(wfmt_val)//'))'
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  call logmsg('Writing '//dataPath(f))
  open(newunit=un, file=f, status='replace')

  write(un,"(a)") 'ncols '//str(nx)
  write(un,"(a)") 'nrows '//str(ny)
  write(un,"(a)") 'xllcorner '//str(west,RRI_FMT__LONLAT)
  write(un,"(a)") 'yllcorner '//str(south,RRI_FMT__LONLAT)
  write(un,"(a)") 'cellsize '//str(cellsize,RRI_FMT__CELLSIZE)
  write(un,"(a,1x,"//str(wfmt_val)//")") 'miss', miss
  do iy = 1, ny
    write(un,wfmt) dat(:,iy)
  enddo

  close(un)
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end subroutine convBin2RRI__core__int4
!===============================================================
!
!===============================================================
subroutine convBin2RRI__core__real(&
  var, f, overwrite, &
  nx, ny, west, south, cellsize, &
  dat, miss &
)
  use c3_rri_const
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'convBin2RRI__core__real'
  character(*), intent(in) :: var
  character(*), intent(in) :: f
  logical     , intent(in) :: overwrite
  integer     , intent(in) :: nx, ny
  real(8)     , intent(in) :: west, south
  real(8)     , intent(in) :: cellsize
  real(4)     , intent(in) :: dat(:,:)
  real(4)     , intent(in) :: miss

  integer :: iy
  character(32) :: wfmt_val, wfmt
  integer :: un

  call logbgn(PRCNAM, MODNAM)
  !-------------------------------------------------------------
  if( .not. overwrite .and. file_exists(f) )then
    call logmsg('Exists: '//dataPath(f))
    call logret(PRCNAM, MODNAM)
    return
  endif
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  selectcase( var )
  case( 'elv' )
    wfmt_val = RRI_FMT__ELV
  case( 'upa' )
    wfmt_val = RRI_FMT__UPA
  case default
    call errend(ERROR_CODE__VALUE, 'var == '//str(var))
  endselect

  wfmt = '('//str(nx)//'(1x,'//str(wfmt_val)//'))'
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  call logmsg('Writing '//dataPath(f))
  open(newunit=un, file=f, status='replace')

  write(un,"(a)") 'ncols '//str(nx)
  write(un,"(a)") 'nrows '//str(ny)
  write(un,"(a)") 'xllcorner '//str(west,RRI_FMT__LONLAT)
  write(un,"(a)") 'yllcorner '//str(south,RRI_FMT__LONLAT)
  write(un,"(a)") 'cellsize '//str(cellsize,RRI_FMT__CELLSIZE)
  write(un,"(a,1x,"//str(wfmt_val)//")") 'miss', miss
  do iy = 1, ny
    write(un,wfmt) dat(:,iy)
  enddo

  close(un)
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end subroutine convBin2RRI__core__real
!===============================================================
!
!===============================================================
end module mod_make_model_data
