module lib_array
  use lib_array_realloc
  use lib_array_copy
  use lib_array_reverse
  use lib_array_sort
  implicit none
  private
  !-------------------------------------------------------------
  ! lib_array_realloc
  !-------------------------------------------------------------
  public :: realloc
  !-------------------------------------------------------------
  ! lib_array_copy
  !-------------------------------------------------------------
  public :: cpval
  public :: cparr
  !-------------------------------------------------------------
  ! lib_array_reverse
  !-------------------------------------------------------------
  public :: reverse
  public :: reversed
  !-------------------------------------------------------------
  ! lib_array_sort
  !-------------------------------------------------------------
  public :: sort
  public :: sort2
  public :: argsort
  public :: sorted
  public :: search
  public :: search2
  public :: search_nearest
  public :: search_linear
  !-------------------------------------------------------------
end module lib_array
