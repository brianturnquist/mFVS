!=======================!
!   dispatch : esdlay   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for ESDLAY (SP09 + MOD14). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the program
! or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: ESDLAY_AK (AK); ESDLAY_EM (EM); ESDLAY_VBASE (CI, IE, KT).
! dispatch/esdlay_ext.f90 keeps the legacy external symbols (ESDLAY) for
! callers outside the model.
module ESDLAY_MOD
  implicit none
  private

  public :: ESDLAY, ESDLAY_BIND

  abstract interface
    subroutine ESDLAY_IFACE(ISPE,IAS,DRAW,DELAY)
      implicit none
      integer :: ISPE
      integer :: IAS
      real :: DRAW
      real :: DELAY
    end subroutine ESDLAY_IFACE
  end interface

  procedure(ESDLAY_IFACE), pointer :: ESDLAY_IMPL => null()

contains

  subroutine ESDLAY_BIND(IMPL)
    procedure(ESDLAY_IFACE) :: IMPL
    ESDLAY_IMPL => IMPL
  end subroutine ESDLAY_BIND

  subroutine ESDLAY(ISPE,IAS,DRAW,DELAY)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: ISPE
    integer :: IAS
    real :: DRAW
    real :: DELAY
    if (.not.associated(ESDLAY_IMPL)) call DISPATCH_UNBOUND('ESDLAY')
    call ESDLAY_IMPL(ISPE,IAS,DRAW,DELAY)
  end subroutine ESDLAY

end module ESDLAY_MOD
