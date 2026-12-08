!==========================!
!   dispatch : exorganon   !
!==========================!
! DISPATCH $Id$
! Per-variant dispatcher for the ORGANON extension's entry points ORIN,
! ORGTRIP, ORGTAB and GETORGV (SP08 + MOD14). Callers import the names from
! this module, so the compiler checks their arguments. Each call goes to the
! implementation that the variant table binds at selection: a variant
! that links the extension binds its real routines, and one that does not binds
! the stubs that reproduce the former stub library. Implementations by suffix:
! _ORGANON (OC, OP); _VORGANON (OC, OP); the stubs (AK, BC, BM, CA, CI, CR, CS,
! EC, EM, IE, KT, LS, NC, NE, ON, PN, SN, SO, TT, UT, WC, WS).
! dispatch/exorganon_ext.f90 keeps the legacy external symbols for callers
! outside the model.
module EXORGANON_MOD
  implicit none
  private

  public :: ORIN, ORIN_BIND, ORGTRIP, ORGTRIP_BIND, ORGTAB, ORGTAB_BIND
  public :: GETORGV, GETORGV_BIND

  public :: ORIN_IFACE
  public :: ORGTRIP_IFACE
  public :: ORGTAB_IFACE
  public :: GETORGV_IFACE

  abstract interface
    subroutine ORIN_IFACE(DEBUG,LKECHO,LNOTRE)
      implicit none
      logical :: DEBUG
      logical :: LKECHO
      logical :: LNOTRE
    end subroutine ORIN_IFACE
    subroutine ORGTRIP_IFACE(I,ITFN)
      implicit none
      integer :: I
      integer :: ITFN
    end subroutine ORGTRIP_IFACE
    subroutine ORGTAB_IFACE()
      implicit none
    end subroutine ORGTAB_IFACE
    subroutine GETORGV_IFACE(I,VALU)
      implicit none
      integer :: I
      real :: VALU
    end subroutine GETORGV_IFACE
  end interface

  procedure(ORIN_IFACE), pointer :: ORIN_IMPL => null()
  procedure(ORGTRIP_IFACE), pointer :: ORGTRIP_IMPL => null()
  procedure(ORGTAB_IFACE), pointer :: ORGTAB_IMPL => null()
  procedure(GETORGV_IFACE), pointer :: GETORGV_IMPL => null()

contains

  subroutine ORIN_BIND(IMPL)
    procedure(ORIN_IFACE) :: IMPL
    ORIN_IMPL => IMPL
  end subroutine ORIN_BIND

  subroutine ORIN(DEBUG,LKECHO,LNOTRE)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    logical :: DEBUG
    logical :: LKECHO
    logical :: LNOTRE
    if (.not.associated(ORIN_IMPL)) call DISPATCH_UNBOUND('ORIN')
    call ORIN_IMPL(DEBUG,LKECHO,LNOTRE)
  end subroutine ORIN

  subroutine ORGTRIP_BIND(IMPL)
    procedure(ORGTRIP_IFACE) :: IMPL
    ORGTRIP_IMPL => IMPL
  end subroutine ORGTRIP_BIND

  subroutine ORGTRIP(I,ITFN)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: I
    integer :: ITFN
    if (.not.associated(ORGTRIP_IMPL)) call DISPATCH_UNBOUND('ORGTRIP')
    call ORGTRIP_IMPL(I,ITFN)
  end subroutine ORGTRIP

  subroutine ORGTAB_BIND(IMPL)
    procedure(ORGTAB_IFACE) :: IMPL
    ORGTAB_IMPL => IMPL
  end subroutine ORGTAB_BIND

  subroutine ORGTAB()
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    if (.not.associated(ORGTAB_IMPL)) call DISPATCH_UNBOUND('ORGTAB')
    call ORGTAB_IMPL()
  end subroutine ORGTAB

  subroutine GETORGV_BIND(IMPL)
    procedure(GETORGV_IFACE) :: IMPL
    GETORGV_IMPL => IMPL
  end subroutine GETORGV_BIND

  subroutine GETORGV(I,VALU)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: I
    real :: VALU
    if (.not.associated(GETORGV_IMPL)) call DISPATCH_UNBOUND('GETORGV')
    call GETORGV_IMPL(I,VALU)
  end subroutine GETORGV

end module EXORGANON_MOD
