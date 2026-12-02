!======================!
!   dispatch : estab   !
!======================!
! DISPATCH $Id$
! Per-variant dispatcher for ESTAB (SP09 + MOD14). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the program
! or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: ESTAB_AK (AK); ESTAB_ESTB (CI, EM, IE, KT); ESTAB_LS (CS,
! LS, NE); ESTAB_STRP (BC, BM, CA, CR, EC, NC, OC, ON, OP, PN, SN, SO, TT, UT,
! WC, WS). dispatch/estab_ext.f90 keeps the legacy external symbols (ESTAB) for
! callers outside the model.
module ESTAB_MOD
  implicit none
  private

  public :: ESTAB, ESTAB_BIND

  abstract interface
    subroutine ESTAB_IFACE(KDT)
      implicit none
      integer :: KDT
    end subroutine ESTAB_IFACE
  end interface

  procedure(ESTAB_IFACE), pointer :: ESTAB_IMPL => null()

contains

  subroutine ESTAB_BIND(IMPL)
    procedure(ESTAB_IFACE) :: IMPL
    ESTAB_IMPL => IMPL
  end subroutine ESTAB_BIND

  subroutine ESTAB(KDT)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: KDT
    if (.not.associated(ESTAB_IMPL)) call DISPATCH_UNBOUND('ESTAB')
    call ESTAB_IMPL(KDT)
  end subroutine ESTAB

end module ESTAB_MOD
