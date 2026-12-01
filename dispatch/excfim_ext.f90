!===========================!
!   dispatch : excfim_ext   !
!===========================!
! DISPATCH $Id$
! External compatibility wrappers for EXCFIM_MOD's FMCANC, FMCFIM (SP08 +
! MOD14). They keep the legacy external symbol and argument types for callers
! outside the model and for callers not using the module. They are kept apart
! from the module so that no file uses a module it defines.
subroutine FMCANC(IYR,FMOIS,CFTMP,CANBURN,ROS,INTSTY,FCLS)
  use EXCFIM_MOD, only: FMCANC_CHECKED => FMCANC
  implicit none
  integer :: IYR
  integer :: FMOIS
  character(len=8) :: CFTMP
  integer :: CANBURN
  real :: ROS
  real :: INTSTY
  integer :: FCLS
  call FMCANC_CHECKED(IYR,FMOIS,CFTMP,CANBURN,ROS,INTSTY,FCLS)
  return
end subroutine FMCANC

subroutine FMCFIM(IYR,FMD,UWIND,IBYRAM,FLAMEHT,CANBURN,ROS)
  use EXCFIM_MOD, only: FMCFIM_CHECKED => FMCFIM
  implicit none
  integer :: IYR
  integer :: FMD
  real :: UWIND
  real :: IBYRAM
  real :: FLAMEHT
  integer :: CANBURN
  real :: ROS
  call FMCFIM_CHECKED(IYR,FMD,UWIND,IBYRAM,FLAMEHT,CANBURN,ROS)
  return
end subroutine FMCFIM
