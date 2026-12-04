!===============================!
!   base : fvsstd_state_mod
!===============================!
! FVSSTAND output unit and open flag. BLKDAT and the file writer keep their assignments.
module FVSSTD_STATE_MOD
  implicit none
  private

  public :: FSTOPEN, KOLIST

  ! Variables
  logical :: FSTOPEN

  integer :: KOLIST

  !  VARIABLE DEFINITIONS:

  !    FSTOPEN =
  !     KOLIST = UNIT NUMBER WHERE THE TREE DATA WILL BE WRITTEN
  !              FOR INPUT TO THE FVSSTAND POST-PROCESSOR.
  !              DEFAULT = 27; SET IN **BLKDAT**
end module FVSSTD_STATE_MOD
