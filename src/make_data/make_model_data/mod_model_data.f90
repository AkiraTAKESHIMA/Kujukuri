module mod_model_data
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
  public :: makeModelNetworkData
  public :: makeRiverSurface
  public :: makeModelCrossSectionData
  public :: convBin2RRI
  !-------------------------------------------------------------
  ! Private module variables
  !-------------------------------------------------------------
  character(CLEN_PROC), parameter :: MODNAM = 'mod_model_data'

  type, extends(cmn_meshisct_) :: meshisct_
    integer :: typ
  end type

  type, extends(cmn_node_) :: node_
    logical :: is_outlet
    integer :: iSec
  end type

  type connection_
    integer :: jCh
    integer :: jNode
    integer :: jSec
    integer :: iSec
    integer :: jEdge
  end type

  type edge_
    real(8) :: pos
    logical :: is_outlet
    real(8) :: lon, lat
    real(8) :: downleng
    integer :: nConn
    type(connection_), pointer :: conn(:)
  end type

  type bank_
    real(8) :: lon1, lat1, lon2, lat2
    type(meshisct_) :: meshisct
  end type

  type surface_
    integer :: n
    real(8), pointer :: lon(:), lat(:)
  end type

  type segment_
    type(surface_) :: surface
    real(8) :: leng
    real(8) :: upa
  end type

  type section_
    integer :: i  ! section index in the network
    integer :: jCh  ! channel index in the network
    integer :: jSec  ! local index in the channel
    integer :: nSeg
    integer, pointer :: jSeg(:)  !(nSeg)
    real(8), pointer :: pos0(:), pos1(:)  !(nSeg)
    type(segment_), pointer :: segment(:)  !(nSeg)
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
    integer :: nSeg
    type(segment_), pointer :: segment(:)  !(nSeg)
    type(meshisct_) :: meshisct
    real(8) :: upa_min, upa_max
  end type

  type, extends(cmn_watsys_) :: watsys_
  end type

  type, extends(cmn_nwknode_) :: nwknode_
  end type

  type, extends(cmn_network_) :: network_
    type(watsys_), pointer :: wsys(:)
    type(channel_), pointer :: channel(:)
    type(nwknode_), pointer :: node(:)
    integer :: nSec
    integer :: nSeg
    type(section_), pointer :: section(:)
    integer :: nx, ny, gxs, gxe, gys, gye
    real(8) :: west, east, south, north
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
    get_f_model_network
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'makeModelNetworkData__core'
  character(*), intent(in) :: productName
  real(8)     , intent(in) :: leng_standard  ! [m]
  character(*), intent(in) :: id

  type(cmn_network_) :: cmnnwk
  type(network_) :: nwk
  type(channel_), pointer :: ch, ch2
  type(segment_), pointer :: seg
  type(node_), pointer :: node, node2
  type(nwknode_), pointer :: nwknode
  type(section_), pointer :: sec
  type(edge_), pointer :: edge, edge2
  type(connection_), pointer :: conn
  real(8) :: leng
  real(8) :: leng_section
  real(8) :: leng_acc
  real(8) :: thresh_channel_length
  real(8) :: pos
  real(8) :: pos1_prev
  real(8) :: downleng
  real(8) :: lon, lat
  integer :: jCh, jCh2, jjCh
  integer :: iCh
  integer :: jSec
  integer :: jSeg, jjSeg
  integer :: jPt, jPt0
  integer :: jNode, jNode2
  integer :: iConn
  logical :: is_ok
  integer :: info
  character(8) :: c

  character(CLEN_PATH) :: f
  integer :: un

  real(8), parameter :: LENG_NEXT_LLIM = 1d-8
  real(8), parameter :: THRESH_DIST_BTW_POINTS = 1.d-3
  real(8), parameter :: THRESH_CHANNEL_LENGTH_FRAC = 1d-1

  logical :: debug_this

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
  thresh_channel_length = leng_standard * THRESH_CHANNEL_LENGTH_FRAC

  call logent('Removing points that are very close to the neighbour')

  do jCh = 1, nwk%nCh
    ch => nwk%channel(jCh)
    ch%is_valid = .true.

    ch%nSeg = ch%n - 1

    ch%leng = 0.d0
    do jSeg = 1, ch%nSeg
      call add(ch%leng, dist_earth(ch%lon(jSeg), ch%lat(jSeg), ch%lon(jSeg+1), ch%lat(jSeg+1)))
    enddo

    if( ch%leng < thresh_channel_length )then
      !call erradd('ch%leng < THRESH (ch #'//str(jCh)//')')
      !do jPt = 1, ch%n-1
      !  leng = dist_earth(ch%lon(jPt), ch%lat(jPt), ch%lon(jPt+1), ch%lat(jPt+1))
      !  call errapd(str(jPt,dgt(ch%n))//' '//slonlat(ch%lon(jPt),ch%lat(jPt))//' - '//&
      !    slonlat(ch%lon(jPt+1),ch%lat(jPt+1))//' '//str(leng))
      !enddo
      !call errend('')

      call logmsg('Too short channel removed: ch '//str(jCh)//' leng '//str(ch%leng))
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

    allocate(ch%segment(ch%n-1))
    do jSeg = 1, ch%nSeg
      ch%segment(jSeg)%leng = dist_earth(ch%lon(jSeg), ch%lat(jSeg), ch%lon(jSeg+1), ch%lat(jSeg+1))
    enddo
    ch%leng = sum(ch%segment(:)%leng)
  enddo  ! jCh/

  call logext()
  !-------------------------------------------------------------
  ! Divide channels
  !-------------------------------------------------------------
  call logent('Dividing channels into specified length')

  do jCh = 1, nwk%nCh
debug_this = jCh == 1
    ch => nwk%channel(jCh)
    ch%nSec = 0
    if( .not. ch%is_valid ) cycle

    ch%nSec = max(nint(ch%leng / leng_standard), 1)
    leng_section = ch%leng / ch%nSec
    call logmsg('ch#'//str(jCh)//' points '//str(ch%n)//' sections '//str(ch%nSec)//&
      ' leng '//str(leng_section)//' ('//str(leng_section/leng_standard*1d2,'f6.2')//' %)')
    call setlog('+x2')
    !-----------------------------------------------------------
    ! Determine dividing points
    !-----------------------------------------------------------
    call logent('Determining dividing points')

    allocate(ch%section(ch%nSec))
    do jSec = 1, ch%nSec
      sec => ch%section(jSec)
      sec%nSeg = 0
      allocate(sec%jSeg(4))
      allocate(sec%pos0(4))
      allocate(sec%pos1(4))
    enddo  ! jSec

    leng_acc = 0.d0
    jSeg = 1
    pos1_prev = 0.d0
    do jSec = 1, ch%nSec
      sec => ch%section(jSec)
      sec%nSeg = 0
      do
        if( pos1_prev == 1.d0 )then
          call add(jSeg)
          pos1_prev = 0.d0
        endif
        seg => ch%segment(jSeg)

        if( sec%nSeg == size(sec%jSeg) )then
          call realloc(sec%jSeg, sec%nSeg*2, clear=.false.)
          call realloc(sec%pos0, sec%nSeg*2, clear=.false.)
          call realloc(sec%pos1, sec%nSeg*2, clear=.false.)
        endif
        call add(sec%nSeg)
        sec%jSeg(sec%nSeg) = jSeg
        sec%pos0(sec%nSeg) = pos1_prev
        sec%pos1(sec%nSeg) = min(sec%pos0(sec%nSeg) + (leng_section*jSec - leng_acc) / seg%leng, 1.d0)

        if( jSeg > 1 )then
          leng_acc = sum(ch%segment(:jSeg-1)%leng) + seg%leng * sec%pos1(sec%nSeg)
        else
          leng_acc = seg%leng * sec%pos1(sec%nSeg)
        endif
        !call add(leng_acc, seg%leng*(sec%pos1(sec%nSeg)-sec%pos0(sec%nSeg)))

        pos1_prev = sec%pos1(sec%nSeg)
        if( pos1_prev < 1.d0 ) exit

        if( jSeg == ch%nSeg )then  ! pos1_prev == 1.0
          if( abs(leng_acc/ch%leng - 1.d0)  > 1d-12 )then
            call errend(ERROR_CODE__CONDITION, 'Too large error of accumulated length')
          endif
          exit
        endif
      enddo

      if( debug_this )then
        call logmsg('sec#'//str(jSec)//' seg '//str(sec%jSeg(1))//' ('//str(sec%pos0(1),'f5.3')//&
                    ') - seg '//str(sec%jSeg(sec%nSeg))//' ('//str(sec%pos1(sec%nSeg),'f5.3')//')')
      endif
    enddo  ! jSec

    if( jSeg /= ch%nSeg )then
      call errend(ERROR_CODE__CONDITION, 'jSeg /= ch%nSeg'//&
        ' jCh: '//str(jCh))
    endif

!if( debug_this ) stop

    call logext()
    !-----------------------------------------------------------
    ! Remove tiny divisions
    !-----------------------------------------------------------
    call logent('Removing tiny divisions')

    do jSec = 1, ch%nSec-1
      sec => ch%section(jSec)
      if( sec%pos1(sec%nSeg) == 1.d0 ) cycle

      jSeg = sec%jSeg(sec%nSeg)
      lon = ch%lon(jSeg+1)*sec%pos1(sec%nSeg) + ch%lon(jSeg)*(1.d0-sec%pos1(sec%nSeg))
      lat = ch%lat(jSeg+1)*sec%pos1(sec%nSeg) + ch%lat(jSeg)*(1.d0-sec%pos1(sec%nSeg))
      if( dist_earth(lon, lat, ch%lon(jSeg+1), ch%lat(jSeg+1)) < leng_standard*1d-2 )then
        call logmsg('sec#'//str(jSec)//' pos1 '//str(sec%pos1(sec%nSeg))//' -> 1.0')
        sec%pos1(sec%nSeg) = 1.d0

        sec => ch%section(jSec+1)
        call add(sec%nSeg, -1)
        sec%jSeg(:sec%nSeg) = sec%jSeg(2:sec%nSeg+1)
        sec%pos0(:sec%nSeg) = sec%pos0(2:sec%nSeg+1)
        sec%pos1(:sec%nSeg) = sec%pos1(2:sec%nSeg+1)
      endif
    enddo  ! jSec

    call logext()
    !-----------------------------------------------------------
    ! Calc. coords.
    !-----------------------------------------------------------
    call logent('Calculating coords.')

    do jSec = 1, ch%nSec
      sec => ch%section(jSec)
      call realloc(sec%jSeg, sec%nSeg, clear=.false.)
      call realloc(sec%pos0, sec%nSeg, clear=.false.)
      call realloc(sec%pos1, sec%nSeg, clear=.false.)

      sec%n = sec%nSeg + 1
      allocate(sec%lon(sec%n))
      allocate(sec%lat(sec%n))
      do jjSeg = 1, sec%nSeg
        jSeg = sec%jSeg(jjSeg)
        pos = sec%pos0(jjSeg)
        sec%lon(jjSeg) = ch%lon(jSeg+1)*pos + ch%lon(jSeg)*(1.d0-pos)
        sec%lat(jjSeg) = ch%lat(jSeg+1)*pos + ch%lat(jSeg)*(1.d0-pos)
      enddo
      jSeg = sec%jSeg(sec%nSeg)
      pos = sec%pos1(sec%nSeg)
      sec%lon(sec%n) = ch%lon(jSeg+1)*pos + ch%lon(jSeg)*(1.d0-pos)
      sec%lat(sec%n) = ch%lat(jSeg+1)*pos + ch%lat(jSeg)*(1.d0-pos)

      sec%edge(1)%lon = sec%lon(1)
      sec%edge(1)%lat = sec%lat(1)
      sec%edge(2)%lon = sec%lon(sec%n)
      sec%edge(2)%lat = sec%lat(sec%n)

      sec%leng = 0.d0
      do jSeg = 1, sec%nSeg
        call add(sec%leng, dist_earth(sec%lon(jSeg), sec%lat(jSeg), sec%lon(jSeg+1), sec%lat(jSeg+1)))
      enddo

      if( debug_this )then
        call logmsg('sec#'//str(jSec,dgt(ch%nSec))//&
          ' segment#'//str(sec%jSeg(1),dgt(ch%n))//' '//str(sec%pos0(1),'f5.3')//&
          ' - #'//str(sec%jSeg(sec%nSeg),dgt(ch%n))//' '//str(sec%pos1(sec%nSeg),'f5.3')//&
          ' leng '//str(sec%leng)//' ('//str((sec%leng/leng_section-1.d0)*1d2,'f6.2')//' %)')
      endif
    enddo  ! jSec

    do jNode = 1, 2
      jSec = jNode2jPt(jNode, ch%nSec)
      sec => ch%section(jSec)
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

    do jSec = ch%nSec, 1, -1
      sec => ch%section(jSec)

      sec%edge(2)%downleng = downleng

      call add(downleng, sec%leng)

      sec%edge(1)%downleng = downleng
    enddo
    sec => ch%section(1)
    sec%edge(1)%downleng = ch%node(1)%downleng
    !-----------------------------------------------------------
    ! Determine whether edges are outlet or not
    !-----------------------------------------------------------
    do jSec = 1, ch%nSec
      ch%section(jSec)%edge(:)%is_outlet = .false.
    enddo
    ch%section(1)%edge(1)%is_outlet = ch%node(1)%typ == NODETYPE_NEW__OUT
    ch%section(ch%nSec)%edge(2)%is_outlet = ch%node(2)%typ == NODETYPE_NEW__OUT
    !-----------------------------------------------------------
    call setlog('-x2')
  enddo  ! jCh

  ! Set section indices
  !-------------------------------------------------------------
  nwk%nSec = 0
  do jCh = 1, nwk%nCh
    ch => nwk%channel(jCh)
    if( .not. ch%is_valid ) cycle

    do jSec = 1, ch%nSec
      sec => ch%section(jSec)
      call add(nwk%nSec)
      sec%i = nwk%nSec
    enddo  ! jSec

    do jNode = 1, 2
      node => ch%node(jNode)
      node%iSec = ch%section(jNode2jPt(jNode,ch%nSec))%i
    enddo
  enddo  ! jCh

  call logmsg('Sections: '//str(nwk%nSec))
  call logmsg('Mean section length: '//str(sum(nwk%channel(:)%leng)/nwk%nSec))

  ! Store connection info.
  !-------------------------------------------------------------
  do jCh = 1, nwk%nCh
    ch => nwk%channel(jCh)
    if( .not. ch%is_valid ) cycle

    do jSec = 1, ch%nSec
      sec => ch%section(jSec)
      do jNode = 1, 2
        edge => sec%edge(jNode)

        if( jSec == jNode2jPt(jNode,ch%nSec) )then
          nwknode => nwk%node(ch%node(jNode)%iNode)

          edge%nConn = 0
          do jjCh = 1, nwknode%nCh
            jCh2 = nwknode%jCh(jjCh)
            jNode2 = nwknode%jNode(jjCh)
            ch2 => nwk%channel(jCh2)
            if( .not. ch2%is_valid ) cycle
            if( ch2%node(jNode2)%iSec == sec%i ) cycle
            call add(edge%nConn)
          enddo

          if( edge%nConn > 0 )then
            allocate(edge%conn(edge%nConn))
            edge%nConn = 0
            do jjCh = 1, nwknode%nCh
              jCh2 = nwknode%jCh(jjCh)
              jNode2 = nwknode%jNode(jjCh)

              ch2 => nwk%channel(jCh2)
              if( .not. ch2%is_valid ) cycle

              node2 => ch2%node(jNode2)
              if( node2%iSec == sec%i ) cycle

              call add(edge%nConn)
              conn => edge%conn(edge%nConn)
              conn%jCh = jCh2
              conn%jSec = jNode2jPt(jNode2,ch2%nSec)
              conn%jNode = jNode2
              conn%iSec = node2%iSec
              conn%jEdge = jNode2
            enddo  ! jjCh
          endif
        else
          edge%nConn = 1
          allocate(edge%conn(1))
          conn => edge%conn(1)
          conn%jCh = jCh
          conn%jNode = 0
          if( jNode == 1 )then  ! connected to upstream
            conn%jSec = jSec - 1
            conn%iSec = sec%i - 1
            conn%jEdge = 2
          else  ! connected to downstream
            conn%jSec = jSec + 1
            conn%iSec = sec%i + 1
            conn%jEdge = 1
          endif
        endif

        ! Check
        do iConn = 1, edge%nConn
          conn => edge%conn(iConn)
          edge2 => nwk%channel(conn%jCh)%section(conn%jSec)%edge(conn%jEdge)
          if( edge%lon /= edge2%lon .or. edge%lat /= edge2%lat )then
            call errend(ERROR_CODE__CONDITION, &
              'Coords. of edges mismatch.')
          endif
        enddo  ! iConn

      enddo  ! jNode
    enddo  ! jSec
  enddo  ! jCh

  call logext()
  !-------------------------------------------------------------
  ! Output
  !-------------------------------------------------------------

  ! Text
  !-------------------------------------------------------------
  f = get_f_model_network(productName, nwk%id, 'txt')
  call logmsg('Writing '//dataPath(f))
  call mkdir(dirname(f))
  open(newunit=un, file=f, status='replace')

  write(un,"(a)") 'channels '//str(nwk%nCh)
  write(un,"(a)") 'sections '//str(nwk%nSec)

  iCh = 0
  do jCh = 1, nwk%nCh
    ch => nwk%channel(jCh)

    write(un,"(a)") 'channel '//str(jCh)//' sections '//str(ch%nSec)

    do jSec = 1, ch%nSec
      sec => ch%section(jSec)

      write(un,"(a)") 'section '//str(sec%i)
      write(un,"(a)") '  index_channel '//str(jCh)//' index_section '//str(jSec)
      write(un,"(a)") '  node_outlet '//str(sec%edge(:)%is_outlet)
      write(un,"(a)") '  distToMouth '//str(sec%edge(:)%downleng,'f10.2')
      write(un,"(a)") '  points '//str(sec%n)
      write(un,"(a)") '  lon '//str(sec%lon,'f12.7')
      write(un,"(a)") '  lat '//str(sec%lat,'f12.7')

      do jNode = 1, 2
        edge => sec%edge(jNode)
        if( jNode == 1 )then
          c = 'up'
        else
          c = 'down'
        endif
        write(un,"(a)") '  edge_'//str(c)//' connections '//str(edge%nConn)
        do iConn = 1, edge%nConn
          conn => edge%conn(iConn)
          write(un,"(a)") '    section '//str(conn%iSec)//' edge '//str(conn%jEdge)
        enddo  ! iConn
      enddo  ! jNode

    enddo  ! jSec/
  enddo  ! jCh/

  close(un)

  ! Json
  !-------------------------------------------------------------
  f = get_f_model_network(productName, nwk%id, 'json')
  call logmsg('Writing '//dataPath(f))
  call mkdir(dirname(f))
  open(newunit=un, file=f, status='replace')

  write(un,"(a)") '['

  do jCh = 1, nwk%nCh
    ch => nwk%channel(jCh)
    do jSec = 1, ch%nSec
      sec => ch%section(jSec)

      write(un,"(2x,a)") '{'
      write(un,"(4x,a)") '"index": '//str(sec%i)//','
      write(un,"(4x,a)") '"channel_index": '//str(jCh)//','
      write(un,"(4x,a)") '"section_index_local": '//str(jSec)//','
      write(un,"(4x,a)") '"lons": ['//str(sec%lon,'f20.15',', ')//'],'
      write(un,"(4x,a)") '"lats": ['//str(sec%lat,'f20.15',', ')//'],'
      write(un,"(4x,a)") '"edges": ['
      do jNode = 1, 2
        edge => sec%edge(jNode)
        write(un,"(6x,a)") '{'
        write(un,"(8x,a)") '"is_outlet": '//jsonBool(edge%is_outlet)//','
        write(un,"(8x,a)") '"distToMouth": '//str(edge%downleng)//','
        write(un,"(8x,a)") '"connections": ['
        do iConn = 1, edge%nConn
          conn => edge%conn(iConn)
          write(un,"(10x,a)") '{'
          write(un,"(12x,a)") '"section": '//str(conn%iSec)//','
          write(un,"(12x,a)") '"edge": '//str(conn%jEdge)
          write(un,"(10x,a)") '}'//jsonComma(iConn,edge%nConn)
        enddo  ! iConn
        write(un,"(8x,a)") ']'
        write(un,"(6x,a)") '}'//jsonComma(jNode,2)
      enddo  ! jEdge
      write(un,"(4x,a)") ']'
      write(un,"(2x,a)") '}'//jsonComma(sec%i,nwk%nSec)
    enddo  ! jSec
  enddo  ! jCh

  write(un,"(a)") ']'
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  deallocate(nwk%wsys)
  deallocate(nwk%channel)
  deallocate(nwk%node)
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
subroutine makeRiverSurface(&
  meshType, resl, modelNetworkName, crossSectionName, id &
)
  use c3_joint_const, only: &
    MESHTYPE__JFLW
  use c3_jflw_const, only: &
    jflw_set_resolution
  use c2_strnk_io, only: &
    get_f_lst_networks_channel
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'makeRiverSurface'
  character(*), intent(in) :: meshType
  character(*), intent(in) :: resl
  character(*), intent(in) :: modelNetworkName
  character(*), intent(in) :: crossSectionName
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
  call makeRiverSurface__core(&
    meshType, resl, modelNetworkName, crossSectionName, id &
  )
end subroutine core
!---------------------------------------------------------------
end subroutine makeRiverSurface
!===============================================================
!
!===============================================================
subroutine makeRiverSurface__core(&
  meshType, resl, modelNetworkName, crossSectionName, id &
)
  use c1_obs_params
  use c2_strnk_const
  use c2_strnk_io, only: &
    read_network_mesh_domain, &
    get_f_network_mesh      , &
    get_f_network_meshisct
  use c3_joint_const
  use c3_joint_io, only: &
    get_f_model_network
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'makeRiverSurface__core'
  character(*), intent(in) :: meshType
  character(*), intent(in) :: resl
  character(*), intent(in) :: modelNetworkName
  character(*), intent(in) :: crossSectionName
  character(*), intent(in) :: id

  type(network_) :: nwk
  type(channel_), pointer :: ch
  type(section_), pointer :: sec
  type(segment_), pointer :: seg
  type(surface_), pointer :: sfc
  type(meshisct_), pointer :: ci

  real(4), allocatable :: upamap(:,:)
  integer(1), allocatable :: iscmap(:,:)
  real(8) :: width_s, width_c, depth_s, depth_c, hight_s, hight_c
  real(8) :: width
  integer :: jCh
  integer :: iSec
  integer :: jSec
  integer :: jSeg
  integer :: jNode
  integer :: n, i

  character(CLEN_PATH) :: f
  integer :: un
  character :: c_

  integer :: ndiv_circle = 60
  integer :: ndiv_line = 10 + 1

  call logbgn(PRCNAM, MODNAM, '-p -x2')
  !-------------------------------------------------------------
  ! Load input data
  !-------------------------------------------------------------
  call logent('Loading input data')

  allocate(character(1) :: nwk%id)
  nwk%id = id

  ! Domain
  call read_network_mesh_domain(&
    resl, nwk%id, &
    nwk%nx, nwk%ny, nwk%gxs, nwk%gxe, nwk%gys, nwk%gye, &
    nwk%west, nwk%east, nwk%south, nwk%north, &
    echo=.true. &
  )

  ! Model network
  f = get_f_model_network(modelNetworkName, nwk%id, 'txt')
  call logmsg('Reading '//dataPath(f))
  open(newunit=un, file=f, status='old')

  read(un,*) c_, nwk%nCh
  read(un,*) c_, nwk%nSec
  allocate(nwk%channel(nwk%nCh))
  allocate(nwk%section(nwk%nSec))

  iSec = 0  ! section index in the network
  do jCh = 1, nwk%nCh
    ch => nwk%channel(jCh)

    read(un,*) c_, c_, c_, ch%nSec

    allocate(ch%section(ch%nSec))

    do jSec = 1, ch%nSec
      call add(iSec)
      ch%section(jSec)%i = iSec
      sec => nwk%section(iSec)

      read(un,*) c_, sec%i  ! = iSec
      read(un,*) c_, sec%jCh, c_, sec%jSec
      read(un,*) c_, sec%edge(:)%is_outlet
      read(un,*) ! distToMouth
      read(un,*) c_, sec%n
      allocate(sec%lon(sec%n))
      allocate(sec%lat(sec%n))
      read(un,*) c_, sec%lon(:)
      read(un,*) c_, sec%lat(:)

      sec%edge(1)%lon = sec%lon(1)
      sec%edge(1)%lat = sec%lat(1)
      sec%edge(2)%lon = sec%lon(sec%n)
      sec%edge(2)%lat = sec%lat(sec%n)

      sec%nSeg = sec%n - 1
      allocate(sec%segment(sec%nSeg))

      do jNode = 1, 2
        read(un,*) c_, c_, n  ! connections
        do i = 1, n
          read(un,*)
        enddo
      enddo
    enddo  ! iSec
  enddo  ! jCh

  close(un)

  call logext()
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  selectcase( crossSectionName )
  case( 'Takeshima2025' )
    call read_rivwth_params(&
      crossSectionName, &
      width_c, width_s, depth_s, depth_c, hight_s, hight_c &
    )
  endselect
  !-------------------------------------------------------------
  ! Calc. river width from upper area
  !-------------------------------------------------------------
  call logent('Calculating river width from upper area')

  allocate(upamap(nwk%gxs:nwk%gxe,nwk%gys:nwk%gye))
  allocate(iscmap(nwk%gxs:nwk%gxe,nwk%gys:nwk%gye))

  f = get_f_network_mesh(resl, 'upa', nwk%id, opt_var=VAROPT__FITDIR)
  call logmsg('Reading '//dataPath(f))
  call rbin(upamap, f, dtype=DTYPE_REAL)

  f = get_f_network_mesh(resl, 'isc', nwk%id)
  call logmsg('Reading '//dataPath(f))
  call rbin(iscmap, f, dtype=DTYPE_INT1)

  f = get_f_network_meshisct(meshType, resl, nwk%id)
  call logmsg('Reading '//dataPath(f))
  open(newunit=un, file=f, form='unformatted', access='sequential', status='old')

  read(un)  ! nwk%nCh

  do jCh = 1, nwk%nCh
    ci => nwk%channel(jCh)%meshisct
    read(un) ci%n
    allocate(ci%gx(ci%n))
    allocate(ci%gy(ci%n))
    allocate(ci%val(ci%n))
    read(un) ci%gx
    read(un) ci%gy
    read(un) ci%val
  enddo  ! jCh
  close(un)

  call calc_segment_upper_area(nwk, upamap, iscmap)

!  open(newunit=un, file='tmp/channel_upa.txt', status='replace')
!  do jCh = 1, nwk%nCh
!    ch => nwk%channel(jCh)
!    write(un,*) ch%upa_min, ch%upa_max
!  enddo
!  close(un)

  deallocate(upamap)
  deallocate(iscmap)

  call logext()
stop
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  call logent('Making envelope')

  open(newunit=un, file='tmp/surface.txt', status='replace')
  write(un,"(a)") 'sections '//str(nwk%nSec)

  do iSec = 1, nwk%nSec
    sec => nwk%section(iSec)
!    if( iSec /= 20 ) cycle
    call logmsg('sec '//str(iSec)//' nSeg '//str(sec%nSeg))
    write(un,"(a)") 'section#'//str(iSec)//' segments '//str(sec%nSeg)

    do jSeg = 1, sec%nSeg
      seg => sec%segment(jSeg)
      sfc => seg%surface

      call make_segment_envelope(&
        sec%lon(jSeg), sec%lat(jSeg), sec%lon(jSeg+1), sec%lat(jSeg+1), &
        width, ndiv_circle, ndiv_line, &
        sfc &
      )

      write(un,"(a)") 'segment#'//str(jSeg)
      write(un,"(a)") str(sfc%lon,'f20.15',' ')
      write(un,"(a)") str(sfc%lat,'f20.15',' ')
    enddo  ! jSeg
  enddo  ! iSec

  close(un)

  call logext()
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end subroutine makeRiverSurface__core
!===============================================================
!
!===============================================================
subroutine calc_segment_upper_area(nwk, upamap, iscmap)
  use c2_strnk_const
  use c3_joint_geometry, only: &
    calc_segment_mesh_intersection
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'calc_segment_upper_area'
  type(network_), intent(inout) :: nwk
  real(4)   , intent(in) :: upamap(nwk%gxs:,nwk%gys:)
  integer(1), intent(in) :: iscmap(nwk%gxs:,nwk%gys:)

  type(channel_), pointer :: ch
  type(meshisct_), pointer :: ci
  type(section_), pointer :: sec
  type(segment_), pointer :: seg
  real(4), pointer :: lst_upa(:)
  real(8), pointer :: lst_leng(:)
  integer, pointer :: lst_gx(:), lst_gy(:)
  real(8) :: upa, upa0, upa1
  real(8) :: leng
  integer :: gx, gy
  integer :: jCh
  integer :: iSec
  integer :: jSec
  integer :: jSeg
  integer :: iSeg
  integer :: iSeg_miss0, iSeg_miss1
  integer :: n, nn, i

  integer :: info

  real(8), parameter :: LENG_FRAC = 0.9d0

  call logbgn(PRCNAM, MODNAM, '-p -x2')
  !-------------------------------------------------------------
  ! Calc. upper area of channels
  !-------------------------------------------------------------
  call logent('Calculating upper area of each channel')

  nullify(lst_upa)
  nullify(lst_leng)

  do jCh = 1, nwk%nCh
    ch => nwk%channel(jCh)
    ci => ch%meshisct

    call realloc(lst_upa, max(size(lst_upa), ci%n), clear=.true.)
    call realloc(lst_leng, max(size(lst_leng), ci%n), clear=.true.)

    ci%typ = MESHISCT__NO
    do i = 1, ci%n
      selectcase( iscmap(ci%gx(i),ci%gy(i)) )
      case( MESHISCT__NO )
        continue
      case( MESHISCT__NETWORK )
        if( ci%typ == MESHISCT__NO ) ci%typ = MESHISCT__NETWORK
      case( MESHISCT__ISOLATED )
        ci%typ = MESHISCT__NETWORK
      case default
        call errend(ERROR_CODE__VALUE, 'iscmap('//str((/ci%gx(i),ci%gy(i)/),',')//') == '//&
          str(iscmap(ci%gx(i),ci%gy(i))))
      endselect
    enddo

    selectcase( ci%typ )
    !-----------------------------------------------------------
    ! Case: NO (ERROR)
    case( MESHISCT__NO )
      call errend(ERROR_CODE__VALUE, 'ci%typ == '//str(ci%typ))
    !-----------------------------------------------------------
    ! Case: Network channel
    ! - It should not include "isolated" mesh
    case( MESHISCT__NETWORK )
      n = 0
      leng = 0.d0
      do i = 1, ci%n
        call add(leng, ci%val(i))

        selectcase( iscmap(ci%gx(i),ci%gy(i)) )
        case( MESHISCT__NO )
          continue
        case( MESHISCT__NETWORK )
          call add(n)
          lst_upa(n) = upamap(ci%gx(i),ci%gy(i))
          lst_leng(n) = leng
        case( MESHISCT__ISOLATED )
          call errend(ERROR_CODE__CONDITION, &
            'ci%typ = NETWORK and isc = ISOLATED')
        case default
          call errend(ERROR_CODE__VALUE)
        endselect
      enddo  ! i
    !-----------------------------------------------------------
    ! Case: Isolated channel (= bifurcation)
    ! - It counts only "isolated" mesh
    case( MESHISCT__ISOLATED )
      n = 0
      leng = 0.d0
      do i = 1, ci%n
        call add(leng, ci%val(i))

        selectcase( iscmap(ci%gx(i),ci%gy(i)) )
        case( MESHISCT__NO )
          continue
        case( MESHISCT__NETWORK )
          continue
        case( MESHISCT__ISOLATED )
          call add(n)
          lst_upa(n) = upamap(ci%gx(i),ci%gy(i))
          lst_leng(n) = leng
        case default
          call errend(ERROR_CODE__VALUE)
        endselect
      enddo  ! i
    !-----------------------------------------------------------
    ! Case: ERROR
    case default
      call errend(ERROR_CODE__VALUE, 'ci%typ == '//str(ci%typ))
    endselect

    if( n > 7 )then
      call logmsg('ch#'//str(jCh,dgt(nwk%nCh))//' upa '//str(lst_upa(:3),'es10.3',', ')//', ..., '//str(lst_upa(n-2:n),'es10.3',', '))
    else
      call logmsg('ch#'//str(jCh,dgt(nwk%nCh))//' upa: '//str(lst_upa(:n),'es10.3',', '))
    endif

    do nn = 1, n
      if( lst_leng(nn) >= leng*LENG_FRAC ) exit
    enddo
    !call sort(lst_upa(:nn))

    !ch%upa_min = minval(lst_upa(:nn))
    !ch%upa_max = ch%upa_min + (maxval(lst_upa(:nn)) - ch%upa_min)*leng/lst_leng(nn)
    ch%upa_min = minval(lst_upa(2:n-1))
    ch%upa_max = maxval(lst_upa(2:n-1))
    call logmsg('  min: '//str(ch%upa_min)//' max: '//str(ch%upa_max))
  enddo  ! jCh

  call realloc(lst_upa, 0)
  call realloc(lst_leng, 0)

  call logext()
  !-------------------------------------------------------------
  ! Calc. upper area of segments from the map
  !-------------------------------------------------------------
  call logent('Calculating upper area of each segment from upper area map')

  nullify(lst_gx, lst_gy, lst_leng)

  do iSec = 1, nwk%nSec
    sec => nwk%section(iSec)
    ch => nwk%channel(sec%jCh)
    ci => ch%meshisct

    do jSeg = 1, sec%nSeg
      seg => sec%segment(jSeg)

      call calc_segment_mesh_intersection(&
        sec%lon(jSeg), sec%lat(jSeg), sec%lon(jSeg+1), sec%lat(jSeg+1), &
        n, lst_gx, lst_gy, lst_leng, &
        .false., info &
      )
      if( info /= 0 )then
        call errend()
      endif

      leng = 0.d0
      upa = 0.d0

      selectcase( ci%typ )
      !---------------------------------------------------------
      ! Case: 
      case( MESHISCT__NETWORK )
        do i = 1, n
          gx = lst_gx(i)
          gy = lst_gy(i)
          selectcase( iscmap(gx,gy) )
          case( MESHISCT__NO )
            continue
          case( MESHISCT__NETWORK )
            call add(upa, upamap(gx,gy) * lst_leng(i))
            call add(leng, lst_leng(i))
          case( MESHISCT__ISOLATED )
            call errend(ERROR_CODE__CONDITION, &
              'ci%typ = NETWORK and isc = ISOLATED')
          case default
            call errend(ERROR_CODE__VALUE, 'ci%typ == NETWORK')
          endselect
        enddo  ! i
      !---------------------------------------------------------
      ! Case: Isolated channel (bifurcation)
      case( MESHISCT__ISOLATED )
        do i = 1, n
          gx = lst_gx(i)
          gy = lst_gy(i)
          selectcase( iscmap(gx,gy) )
          case( MESHISCT__NO )
            continue
          case( MESHISCT__NETWORK )
            continue
          case( MESHISCT__ISOLATED )
            call add(upa, upamap(gx,gy) * lst_leng(i))
            call add(leng, lst_leng(i))
          case default
            call errend(ERROR_CODE__VALUE, 'ci%typ == NETWORK')
          endselect
        enddo  ! i
      endselect
      !---------------------------------------------------------
      !
      !---------------------------------------------------------
      if( leng > 0.d0 )then
        seg%upa = upa / leng
      else
        seg%upa = 0.d0
      endif
      !---------------------------------------------------------
      call realloc(lst_gx, 0)
      call realloc(lst_gy, 0)
      call realloc(lst_leng, 0)
    enddo  ! jSeg
  enddo  ! iSec

  call logext()
  !-------------------------------------------------------------
  ! Filling missing values of upa of segments
  !-------------------------------------------------------------
  call logent('Filling missing values of upper area of the segments')

  do jCh = 1, nwk%nCh
    ch => nwk%channel(jCh)
    ch%nSeg = 0
    do jSec = 1, ch%nSec
      call add(ch%nSeg, nwk%section(ch%section(jSec)%i)%nSeg)
    enddo
  enddo
  allocate(lst_upa(maxval(nwk%channel(:)%nSeg)))

  do jCh = 1, nwk%nCh
    ch => nwk%channel(jCh)
    !call logent('ch#'//str(jCh)//' nSeg: '//str(ch%nSeg))

    ch%nSeg = 0
    do jSec = 1, ch%nSec
      sec => nwk%section(ch%section(jSec)%i)

      do jSeg = 1, sec%nSeg
        seg => sec%segment(jSeg)
        call add(ch%nSeg)
        lst_upa(ch%nSeg) = seg%upa
        !if( seg%upa == 0.d0 )then
        !  call logmsg('sec#'//str(jSec)//' seg#'//str(jSeg)//' missing')
        !endif
      enddo  ! jSeg
    enddo  ! jSec

    iSeg = 0
    do while( iSeg < ch%nSeg )
      iSeg_miss0 = 0
      iSeg_miss1 = 0
      do while( iSeg < ch%nSeg )
        call add(iSeg)
        if( lst_upa(iSeg) == 0.d0 )then
          iSeg_miss0 = iSeg
          exit
        endif
      enddo
      do while( iSeg < ch%nSeg )
        call add(iSeg)
        if( lst_upa(iSeg) > 0.d0 )then
          iSeg_miss1 = iSeg - 1
          exit
        endif
      enddo

      !call logmsg('miss: '//str(iSeg_miss0)//' : '//str(iSeg_miss1))
      !---------------------------------------------------------
      ! Case: No missing value
      if( iSeg_miss0 == 0 )then
        exit
      !---------------------------------------------------------
      ! Case: Head is not closed by the valid value
      ! e.g., 001111...1111
      elseif( iSeg_miss0 == 1 )then
        if( iSeg_miss1 == 0 )then
          call errend(ERROR_CODE__CONDITION, &
            'iSeg_miss0: '//str(iSeg_miss0)//', iSeg_miss1: '//str(iSeg_miss1)//&
            ' (nSeg: '//str(ch%nSeg)//')')
        endif
        lst_upa(:iSeg_miss1) = lst_upa(iSeg_miss1+1)
      !---------------------------------------------------------
      ! Case: Not closed by the valid value
      ! e.g., 111...110000
      elseif( iSeg_miss1 == 0 )then
        lst_upa(iSeg_miss0:ch%nSeg) = lst_upa(iSeg_miss0-1)
      !---------------------------------------------------------
      ! Case: Both closed by the valid value
      ! e.g., 111...110011
      elseif( iSeg_miss1 > 0 )then
        if( iSeg_miss0 <= 1 .or. iSeg_miss1 >= ch%nSeg )then
          call errend(ERROR_CODE__CONDITION, &
            'iSeg_miss0: '//str(iSeg_miss0)//', iSeg_miss1: '//str(iSeg_miss1)//&
            ' (nSeg: '//str(ch%nSeg)//')')
        endif
        upa0 = lst_upa(iSeg_miss0-1)
        upa1 = lst_upa(iSeg_miss1+1)
        do iSeg = iSeg_miss0, iSeg_miss1
          lst_upa(iSeg) = upa0 + (upa1-upa0) * (iSeg-(iSeg_miss0-1)+1) / (iSeg_miss1-(iSeg_miss0-1)+1)
        enddo
        iSeg_miss0 = 0
        iSeg_miss1 = 0
      endif

    enddo  ! while iSeg < ch%nSeg

    if( any(lst_upa(:ch%nSeg) == 0.d0) )then
      call errend(ERROR_CODE__CONDITION, 'Not all missing values were filled.')
    endif

    !call logext()
  enddo  ! jCh

  call logext()
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end subroutine calc_segment_upper_area
!===============================================================
!
!===============================================================
subroutine make_segment_envelope(&
  lon1, lat1, lon2, lat2, width, ndiv_circle, ndiv_line, &
  sfc &
)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'make_section_surface'
  real(8), intent(in) :: lon1, lat1, lon2, lat2
  real(8), intent(in) :: width  ! [m]
  integer, intent(in) :: ndiv_circle, ndiv_line
  type(surface_), intent(inout) :: sfc

  real(8) :: lonw, latw, lone, late
  real(8) :: rlonw, rlatw, rlone, rlate
  real(8) :: xw, yw, zw, xe, ye, ze
  real(8) :: theta
  real(8) :: xh, yh, zh
  real(8) :: xl, yl, zl
  real(8) :: xc1, yc1, zc1, xc2, yc2, zc2, xc, yc, zc
  real(8) :: rlonc, rlatc
  real(8) :: xt1, yt1, zt1, xt2, yt2, zt2
  real(8) :: lont1, latt1, lont2, latt2
  real(8) :: psi
  real(8) :: dist1, dist2
  integer :: i

  real(8), pointer :: sfc_west(:,:), sfc_east(:,:), &
                      sfc_south(:,:), sfc_north(:,:)

  integer :: un
  logical :: debug_this = .false.

  call logbgn(PRCNAM, MODNAM, '-p -x2')
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  if( debug_this )then
    open(newunit=un, file='tmp/surface.txt', status='replace')
  endif

  sfc%n = ndiv_circle + ndiv_line*2
  allocate(sfc%lon(sfc%n), sfc%lat(sfc%n))

  allocate(sfc_west(1:ndiv_circle/2-1,2))
  allocate(sfc_east(1:ndiv_circle/2-1,2))
  allocate(sfc_south(0:ndiv_line,2))
  allocate(sfc_north(0:ndiv_line,2))

  i = which_is_western(lon1, lon2)
  selectcase( i )
  case( 0, 1 )
    lonw = lon1
    latw = lat1
    lone = lon2
    late = lat2
  case( 2 )
    lonw = lon2
    latw = lat2
    lone = lon1
    late = lat1
  case default
    call errend(ERROR_CODE__VALUE, 'which_is_western() == '//str(i))
  endselect

  if( debug_this )then
    call logmsg('west: '//slonlat(lonw,latw))
    call logmsg('east: '//slonlat(lone,late))
  endif

  rlonw = lonw * d2r
  rlatw = latw * d2r
  rlone = lone * d2r
  rlate = late * d2r

  call traperr( spherical_to_cartesian_rad(rlonw, rlatw, xw, yw, zw) )
  call traperr( spherical_to_cartesian_rad(rlone, rlate, xe, ye, ze) )

  theta = dist_earth(lonw, latw, lone, late) / EARTH_R
  if( debug_this )then
    call logmsg('angle b/w west edge and east edge: '//str(theta*r2d))
  endif
  !-----------------------------------------------------------
  ! Angle
  !-----------------------------------------------------------
  psi = width / EARTH_R  ![rad]
  if( debug_this )then
    call logmsg('psi: '//str(psi*r2d)//' [deg]')
  endif
  !-----------------------------------------------------------
  ! H := normal of plane O-Pw-Pe
  !-----------------------------------------------------------
  call calc_cross_product(xw, yw, zw, xe, ye, ze, xh, yh, zh)
  call normalize_vector(xh, yh, zh)
  !-------------------------------------------------------------
  ! Circle 1 (edge=Pw)
  !
  ! L := normal of plane O-Pw-S, L = H x Pw
  ! S = Pw + uH (u>0)
  !-------------------------------------------------------------
  call calc_cross_product(xh, yh, zh, xw, yw, zw, xl, yl, zl)
  call normalize_vector(xl, yl, zl)

  call calc_coords_ortho_2(&
    xw, yw, zw, xl, yl, zl, psi, &
    xc1, yc1, zc1, xc2, yc2, zc2 &
  )

  if( debug_this )then
    write(un,"(a)") 'circle_west '//str(ndiv_circle/2-1)
    write(un,"(a)") 'center '//str((/lonw,latw/),'f20.15',' ')
  endif

  do i = 1, ndiv_circle/2-1
    call rotate__3d(&
      xc1, yc1, zc1, xw, yw, zw, rad_360deg*i/ndiv_circle, &
      xt1, yt1, zt1 &
    )
    call traperr( cartesian_to_spherical_deg(xt1, yt1, zt1, lont1, latt1) )
    sfc_west(i,1) = lont1
    sfc_west(i,2) = latt1

    if( debug_this )then
      write(un,"(a)") 'west '//str((/lont1,latt1/),'f20.15',' ')
    endif
  enddo
  !-------------------------------------------------------------
  ! Circle 2 (edge=Pe)
  !
  ! L := normal of plane O-Pe-S, L = H x Pe
  ! S = Pe - uH (u>0)
  !-------------------------------------------------------------
  call calc_cross_product(xh, yh, zh, xe, ye, ze, xl, yl, zl)
  call normalize_vector(xl, yl, zl)

  call calc_coords_ortho_2(&
    xe, ye, ze, xl, yl, zl, psi, &
    xc1, yc1, zc1, xc2, yc2, zc2 &
  )

  if( debug_this )then
    write(un,"(a)") 'circle_east '//str(ndiv_circle/2-1)
    write(un,"(a)") 'center '//str((/lone,late/),'f20.15',' ')
  endif

  do i = 1, ndiv_circle/2-1
    call rotate__3d(&
      xc2, yc2, zc2, xe, ye, ze, rad_360deg*i/ndiv_circle, &
      xt2, yt2, zt2 &
    )
    call traperr( cartesian_to_spherical_deg(xt2, yt2, zt2, lont2, latt2) )
    sfc_east(i,1) = lont2
    sfc_east(i,2) = latt2

    if( debug_this )then
      write(un,"(a)") 'east '//str((/lont2,latt2/),'f20.15',' ')
    endif
  enddo
  !-------------------------------------------------------------
  ! Line
  !-------------------------------------------------------------
  if( debug_this )then
    call logmsg('lines')
    write(un,"(a)") 'lines '//str(ndiv_line+1)
  endif

  do i = 0, ndiv_line
    if( debug_this )then
      call logmsg('i = '//str(i))
    endif

    call rotate__3d(&
      xw, yw, zw, xh, yh, zh, theta*i/ndiv_line, &
      xc1, yc1, zc1 &
    )
    call rotate__3d(&
      xe, ye, ze, xh, yh, zh, -theta*(ndiv_line-i)/ndiv_line, &
      xc2, yc2, zc2 &
    )
    xc = (xc1 + xc2) / 2
    yc = (yc1 + yc2) / 2
    zc = (zc1 + zc2) / 2
    call normalize_vector(xc, yc, zc)

    call calc_cross_product(xh, yh, zh, xc, yc, zc, xl, yl, zl)
    call normalize_vector(xl, yl, zl)

    if( debug_this )then
      call logmsg('C('//str((/xc,yc,zc/),'es20.13',', ')//')')
      call logmsg('L('//str((/xl,yl,zl/),'es20.13',', ')//')')
    endif

    call calc_coords_ortho_2(&
      xc, yc, zc, xl, yl, zl, psi, &
      xt1, yt1, zt1, xt2, yt2, zt2 &
    )

    call traperr( cartesian_to_spherical_deg(xt1, yt1, zt1, lont1, latt1) )
    call traperr( cartesian_to_spherical_deg(xt2, yt2, zt2, lont2, latt2) )

    if( debug_this )then
      call traperr( cartesian_to_spherical_rad(xc, yc, zc, rlonc, rlatc) )
      dist1 = dist_earth(rlonc*r2d, rlatc*r2d, lont1, latt1)
      dist2 = dist_earth(rlonc*r2d, rlatc*r2d, lont2, latt2)
      call logmsg('T1'//slonlat(lont1,latt1)//' dist '//str(dist1))
      call logmsg('T2'//slonlat(lont2,latt2)//' dist '//str(dist2))
      write(un,"(a)") 'center '//str((/rlonc*r2d,rlatc*r2d/),'f20.15',' ')
      write(un,"(a)") 'north '//str((/lont1,latt1/),'f20.15',' ')
      write(un,"(a)") 'south '//str((/lont2,latt2/),'f20.15',' ')
    endif

    sfc_north(ndiv_line-i,1) = lont1
    sfc_north(ndiv_line-i,2) = latt1
    sfc_south(i,1) = lont2
    sfc_south(i,2) = latt2
  enddo  ! i

  if( debug_this )then
    close(un)
  endif

  sfc%lon(1:ndiv_circle/2-1) = sfc_west(1:ndiv_circle/2-1,1)
  sfc%lat(1:ndiv_circle/2-1) = sfc_west(1:ndiv_circle/2-1,2)
  sfc%lon(ndiv_circle/2:ndiv_circle/2+ndiv_line) = sfc_south(0:ndiv_line,1)
  sfc%lat(ndiv_circle/2:ndiv_circle/2+ndiv_line) = sfc_south(0:ndiv_line,2)
  sfc%lon(ndiv_circle/2+ndiv_line+1:ndiv_line+ndiv_circle-1) = sfc_east(1:ndiv_circle/2-1,1)
  sfc%lat(ndiv_circle/2+ndiv_line+1:ndiv_line+ndiv_circle-1) = sfc_east(1:ndiv_circle/2-1,2)
  sfc%lon(ndiv_line+ndiv_circle:ndiv_line*2+ndiv_circle) = sfc_north(0:ndiv_line,1)
  sfc%lat(ndiv_line+ndiv_circle:ndiv_line*2+ndiv_circle) = sfc_north(0:ndiv_line,2)
  !---------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end subroutine make_segment_envelope
!===============================================================
!
!===============================================================
subroutine calc_coords_ortho_2(&
  x0, y0, z0, xl, yl, zl, psi, &
  x1, y1, z1, x2, y2, z2 &
)
  implicit none
  real(8), intent(in) :: x0, y0, z0  ! base point A
  real(8), intent(in) :: xl, yl, zl  ! normal of plane OAC
  real(8), intent(in) :: psi  ! [rad]
  real(8), intent(out) :: x1, y1, z1, x2, y2, z2  ! points C1, C2

  real(8) :: u, v

  u = y0*zl - z0*yl  ! a_H
  v = z0*xl - x0*zl  ! b_H

  x1 = x0*cos(psi) + u*sin(psi)
  y1 = y0*cos(psi) + v*sin(psi)
  z1 = (1.d0 - x1**2 - y1**2)**0.5d0

  x2 = x0*cos(psi) - u*sin(psi)
  y2 = y0*cos(psi) - v*sin(psi)
  z2 = (1.d0 - x2**2 - y2**2)**0.5d0
end subroutine
!===============================================================
!
!===============================================================
subroutine get_rotate_matrix__3d(n1, n2, n3, theta, r)
  implicit none
  real(8), intent(in) :: n1, n2, n3  ! unit vector of the axis
  real(8), intent(in) :: theta  ! rotation angle [rad]
  real(8), intent(out) :: r(:,:)  !(3,3)

  real(8) :: s, t

  s = cos(theta)
  t = sin(theta)

  r(1,1) = n1*n1*(1-s) + s
  r(1,2) = n1*n2*(1-s) - n3*t
  r(1,3) = n1*n3*(1-s) + n2*t
  r(2,1) = n2*n1*(1-s) + n3*t
  r(2,2) = n2*n2*(1-s) + s
  r(2,3) = n2*n3*(1-s) - n1*t
  r(3,1) = n3*n1*(1-s) - n2*t
  r(3,2) = n3*n2*(1-s) + n1*t
  r(3,3) = n3*n3*(1-s) + s
end subroutine get_rotate_matrix__3d
!===============================================================
!
!===============================================================
subroutine rotate__3d(&
  xa, ya, za, n1, n2, n3, theta, &
  xb, yb, zb &
)
  implicit none
  real(8), intent(in) :: xa, ya, za  ! point to rotate
  real(8), intent(in) :: n1, n2, n3  ! unit vector of rotation axis
  real(8), intent(in) :: theta  ! rotation angle  ![rad]
  real(8), intent(out) :: xb, yb, zb  ! rotated point

  real(8) :: r(3,3)

  call get_rotate_matrix__3d(n1, n2, n3, theta, r)

  xb = r(1,1)*xa + r(1,2)*ya + r(1,3)*za
  yb = r(2,1)*xa + r(2,2)*ya + r(2,3)*za
  zb = r(3,1)*xa + r(3,2)*ya + r(3,3)*za
end subroutine rotate__3d
!===============================================================
!
!===============================================================
subroutine calc_coords_in_direction(&
  clat, dlon, dlat, dist, lon, lat &
)
  implicit none
  real(8), intent(in) :: clat  ![rad]
  real(8), intent(in) :: dlon, dlat  ![rad]
  real(8), intent(in) :: dist  ![m in unit ellips]
  real(8), intent(out) :: lon, lat  ![rad]

  real(8), parameter :: a = 1.d0  ! semi-major axis
  real(8), parameter :: e2 = EARTH_E2
  real(8) :: s, w

  w = 1.d0 - e2 * sin(clat)**2

  if( dlon == 0.d0 )then
    lat = sign(dist/a * w**3 / (1.d0 - e2), dlat)
    lon = 0.d0
  elseif( dlat == 0.d0 )then
    lat = 0.d0
    lon = sign(dist/a * w / cos(clat), dlon)
  else
    s = dlon / dlat
    lat = sign(dist/a * ( w / (((1.d0 - e2) / w)**2 + (s*cos(clat))**2) )**0.5d0, dlat)
    lon = lat * s
  endif
end subroutine calc_coords_in_direction
!===============================================================
!
!===============================================================
subroutine normalize_vector(x, y, z)
  implicit none
  real(8), intent(inout) :: x, y, z

  real(8) :: d

  d = (x**2 + y**2 + z**2)**0.5d0
  x = x / d
  y = y / d
  z = z / d
end subroutine normalize_vector
!===============================================================
! Calc. relative coords. of the point C1 such that:
! - ($clon,$clat) are means of coords. of C1, C2
! - Distantce b/w C1 and C2 is $dist on the unit ellipsoid
! - The vector (0,0) - C1 is +90 degree from the vector (0,0) - 
!   (dlon,dlat)
!===============================================================
subroutine calc_coords_ortho(&
  clat, dlon, dlat, dist, lon, lat &
)
  implicit none
  real(8), intent(in) :: clat  ! [rad]
  real(8), intent(in) :: dlon, dlat  ! [rad or deg]
  real(8), intent(in) :: dist  ! [m on the unit ellips]
  real(8), intent(out) :: lon, lat  ! [rad]
  
  call calc_coords_in_direction(&
    clat, -dlat, dlon, dist, lon, lat &
  )
end subroutine calc_coords_ortho
!===============================================================
!
!===============================================================
subroutine calc_intersection_plane(&
  xp1, yp1, xp2, yp2, &
  xq1, yq1, xq2, yq2, &
  x, y, pstat, qstat &
)
  implicit none
  real(8), intent(in) :: xp1, yp1, xp2, yp2
  real(8), intent(in) :: xq1, yq1, xq2, yq2
  real(8), intent(out) :: x, y
  integer, intent(out) :: pstat, qstat

  real(8) :: ap, bp, cp, aq, bq, cq

  ap =  yp2 - yp1
  bp = -xp2 + xp1
  cp = -xp1*yp2 + xp2*yp1

  aq =  yq2 - yq1
  bq = -xq2 + xq1
  cq = -xq1*yq2 + xq2*yq1

  if( abs(ap*bq) == abs(aq*bp) )then
    pstat = -1
    qstat = -1
    x = 0.d0
    y = 0.d0
  else
    x = -(cp*bq-cq*bp) / (ap*bq-aq*bp)
    y = -(cp*aq-cq*ap) / (bp*aq-bq*ap)
    pstat = get_stat(x, y, xp1, yp1, xp2, yp2)
    qstat = get_stat(x, y, xq1, yq1, xq2, yq2)
  endif

contains
integer function get_stat(x, y, x1, y1, x2, y2) result(res)
  implicit none
  real(8), intent(in) :: x, y
  real(8), intent(in) :: x1, y1, x2, y2

  if( x > max(x1,x2) .or. x < min(x1,x2) .or. &
      y > max(y1,y2) .or. y < min(y1,y2) )then
    res = 1
  else
    res = 0
  endif
end function get_stat
end subroutine calc_intersection_plane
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
    get_f_model_network     , &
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

  f = get_f_model_network(name_network, id_in, 'txt')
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

  f = get_f_model_crosssection(name_network, name_crosssection, 'width', id_in, 'bin')
  call logmsg('Writing '//dataPath(f))
  call wbin(width, f, replace=.true.)

  f = get_f_model_crosssection(name_network, name_crosssection, 'height', id_in, 'bin')
  call logmsg('Writing '//dataPath(f))
  call wbin(hight, f, replace=.true.)

  f = get_f_model_crosssection(name_network, name_crosssection, 'depth', id_in, 'bin')
  call logmsg('Writing '//dataPath(f))
  call wbin(depth, f, replace=.true.)

  f = get_f_model_crosssection(name_network, name_crosssection, 'levee', id_in, 'bin')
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
  type(cmn_nwknode_), pointer :: cnwknode
  type(watsys_), pointer :: wsys
  type(channel_), pointer :: ch
  type(node_), pointer :: node
  type(nwknode_), pointer :: nwknode
  integer :: jWsys
  integer :: jCh
  integer :: jNode
  integer :: iNode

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
  enddo  ! jWsys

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
    nullify(ch%lon, ch%lat)
    call cparr(cch%lon, ch%lon)
    call cparr(cch%lat, ch%lat)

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
    enddo  ! jNode
  enddo  ! jCh

  nwk%nNode = cmn%nNode
  allocate(nwk%node(nwk%nNode))
  do iNode = 1, nwk%nNode
    nwknode => nwk%node(iNode)
    cnwknode => cmn%node_(iNode)
    nullify(nwknode%jCh, nwknode%jNode, nwknode%iNode)
    nwknode%lon = cnwknode%lon
    nwknode%nCh = cnwknode%nCh
    call cparr(cnwknode%jCh, nwknode%jCh)
    call cparr(cnwknode%jNode, nwknode%jNode)
    call cparr(cnwknode%iNode, nwknode%iNode)
  enddo  ! iNode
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
end module mod_model_data
