!=======================!
!   dispatch : excfim   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for the Canadian crown fire extension's entry points
! FMCANC and FMCFIM (SP08 + MOD14). Callers import the names from this module,
! so the compiler checks their arguments. Each call goes to the implementation
! that the variant's BINDIMPL routine bound when the program or library was
! loaded (base/blkinit.c runs BLKINIT, which calls it): a variant that links
! the extension binds its real routines, and one that does not binds the stubs
! that reproduce the former stub library. Implementations by suffix: _BC (BC,
! ON); the stubs (AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP,
! PN, SN, SO, TT, UT, WC, WS). dispatch/excfim_ext.f90 keeps the legacy
! external symbols for callers outside the model.
module EXCFIM_MOD
  implicit none
  private

  public :: FMCANC, FMCANC_BIND, FMCFIM, FMCFIM_BIND

  abstract interface
    subroutine FMCANC_IFACE(IYR,FMOIS,CFTMP,CANBURN,ROS,INTSTY,FCLS)
      implicit none
      integer :: IYR
      integer :: FMOIS
      character(len=8) :: CFTMP
      integer :: CANBURN
      real :: ROS
      real :: INTSTY
      integer :: FCLS
    end subroutine FMCANC_IFACE
    subroutine FMCFIM_IFACE(IYR,FMD,UWIND,IBYRAM,FLAMEHT,CANBURN,ROS)
      implicit none
      integer :: IYR
      integer :: FMD
      real :: UWIND
      real :: IBYRAM
      real :: FLAMEHT
      integer :: CANBURN
      real :: ROS
    end subroutine FMCFIM_IFACE
  end interface

  procedure(FMCANC_IFACE), pointer :: FMCANC_IMPL => null()
  procedure(FMCFIM_IFACE), pointer :: FMCFIM_IMPL => null()

contains

  subroutine FMCANC_BIND(IMPL)
    procedure(FMCANC_IFACE) :: IMPL
    FMCANC_IMPL => IMPL
  end subroutine FMCANC_BIND

  subroutine FMCANC(IYR,FMOIS,CFTMP,CANBURN,ROS,INTSTY,FCLS)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: IYR
    integer :: FMOIS
    character(len=8) :: CFTMP
    integer :: CANBURN
    real :: ROS
    real :: INTSTY
    integer :: FCLS
    if (.not.associated(FMCANC_IMPL)) call DISPATCH_UNBOUND('FMCANC')
    call FMCANC_IMPL(IYR,FMOIS,CFTMP,CANBURN,ROS,INTSTY,FCLS)
  end subroutine FMCANC

  subroutine FMCFIM_BIND(IMPL)
    procedure(FMCFIM_IFACE) :: IMPL
    FMCFIM_IMPL => IMPL
  end subroutine FMCFIM_BIND

  subroutine FMCFIM(IYR,FMD,UWIND,IBYRAM,FLAMEHT,CANBURN,ROS)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: IYR
    integer :: FMD
    real :: UWIND
    real :: IBYRAM
    real :: FLAMEHT
    integer :: CANBURN
    real :: ROS
    if (.not.associated(FMCFIM_IMPL)) call DISPATCH_UNBOUND('FMCFIM')
    call FMCFIM_IMPL(IYR,FMD,UWIND,IBYRAM,FLAMEHT,CANBURN,ROS)
  end subroutine FMCFIM

end module EXCFIM_MOD
