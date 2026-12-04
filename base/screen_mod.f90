!=====================!
!   base : screen     !
!=====================!
! Shared screen output settings, initialized by the selected variant's BLKDAT.
! NOSCREEN clears LSCRN while leaving the current output unit available to SCREEN.
! Restart files store LSCRN. A fresh process gets JOSCRN from BLKDAT.
module SCREEN_MOD
  implicit none
  private

  integer, save, public :: JOSCRN  ! Fortran unit for screen output
  logical, save, public :: LSCRN   ! Screen output enabled
end module SCREEN_MOD
