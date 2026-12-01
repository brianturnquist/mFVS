!========================!
!   dispatch : fmsfall   !
!========================!
! DISPATCH $Id$
! Per-variant dispatcher for FMSFALL (SP11 + MOD14). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the program
! or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: FMSFALL_BASE (BC, CA, CI, CS, IE, KT, NC, OC, SN, WS);
! FMSFALL_EM (EM); FMSFALL_LS (LS, ON); FMSFALL_NE (NE); FMSFALL_PN (AK, BM,
! EC, OP, PN, WC); FMSFALL_SO (SO); FMSFALL_VUT (CR, TT, UT).
! dispatch/fmsfall_ext.f90 keeps the legacy external symbols (FMSFALL) for
! callers outside the model.
module FMSFALL_MOD
  implicit none
  private

  public :: FMSFALL, FMSFALL_BIND

  abstract interface
    subroutine FMSFALL_IFACE(IYR,KSP,D,ORIGDEN,DENTTL,ISWTCH,RSOFT,RSMAL,DFALLN)
      implicit none
      integer :: IYR
      integer :: KSP
      real :: D
      real :: ORIGDEN
      real :: DENTTL
      integer :: ISWTCH
      real :: RSOFT
      real :: RSMAL
      real :: DFALLN
    end subroutine FMSFALL_IFACE
  end interface

  procedure(FMSFALL_IFACE), pointer :: FMSFALL_IMPL => null()

contains

  subroutine FMSFALL_BIND(IMPL)
    procedure(FMSFALL_IFACE) :: IMPL
    FMSFALL_IMPL => IMPL
  end subroutine FMSFALL_BIND

  subroutine FMSFALL(IYR,KSP,D,ORIGDEN,DENTTL,ISWTCH,RSOFT,RSMAL,DFALLN)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: IYR
    integer :: KSP
    real :: D
    real :: ORIGDEN
    real :: DENTTL
    integer :: ISWTCH
    real :: RSOFT
    real :: RSMAL
    real :: DFALLN
    if (.not.associated(FMSFALL_IMPL)) call DISPATCH_UNBOUND('FMSFALL')
    call FMSFALL_IMPL(IYR,KSP,D,ORIGDEN,DENTTL,ISWTCH,RSOFT,RSMAL,DFALLN)
  end subroutine FMSFALL

end module FMSFALL_MOD
