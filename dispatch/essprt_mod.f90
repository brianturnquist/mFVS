!=======================!
!   dispatch : essprt   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for ESSPRT, ESASID, NSPREC, ASSPTN, SPRTHT (SP09 +
! MOD14). Callers import the names from this module, so the compiler checks
! their arguments. Each call goes to the implementation that the variant table binds at selection. Implementations: ESSPRT_VESTB (AK, CI, EM, IE,
! KT); ESSPRT_VSTRP (BC, BM, CA, CR, CS, EC, LS, NC, NE, OC, ON, OP, PN, SN,
! SO, TT, UT, WC, WS). ESSPRT has implementations with different argument
! lists, so its name is a generic interface with one specific per argument list
! and no legacy external symbol; each variant binds only the specific its
! implementation has. dispatch/essprt_ext.f90 keeps the legacy external symbols
! (ESASID, NSPREC, ASSPTN, SPRTHT) for callers outside the model.
module ESSPRT_MOD
  implicit none
  private

  public :: ESSPRT, ESSPRT_ARGS4_BIND, ESSPRT_ARGS5_BIND, ESASID, ESASID_BIND
  public :: NSPREC, NSPREC_BIND, ASSPTN, ASSPTN_BIND, SPRTHT, SPRTHT_BIND

  public :: ESSPRT_ARGS4_IFACE
  public :: ESSPRT_ARGS5_IFACE
  public :: ESASID_IFACE
  public :: NSPREC_IFACE
  public :: ASSPTN_IFACE
  public :: SPRTHT_IFACE

  abstract interface
    subroutine ESSPRT_ARGS4_IFACE(VAR,ISPC,PREM,DSTMP)
      implicit none
      character(len=2) :: VAR
      integer :: ISPC
      real :: PREM
      real :: DSTMP
    end subroutine ESSPRT_ARGS4_IFACE
    subroutine ESSPRT_ARGS5_IFACE(VAR,ISPC,NSPT,PREM,DSTMP)
      implicit none
      character(len=2) :: VAR
      integer :: ISPC
      integer :: NSPT
      real :: PREM
      real :: DSTMP
    end subroutine ESSPRT_ARGS5_IFACE
    subroutine ESASID_IFACE(VAR,INDXAS)
      implicit none
      character(len=2) :: VAR
      integer :: INDXAS
    end subroutine ESASID_IFACE
    subroutine NSPREC_IFACE(VAR,ISPC,NMSPRC,DSTMP)
      implicit none
      character(len=2) :: VAR
      integer :: ISPC
      integer :: NMSPRC
      real :: DSTMP
    end subroutine NSPREC_IFACE
    subroutine ASSPTN_IFACE(ISHAG,ASBAR,ASTPAR,PREM,TREES)
      implicit none
      integer :: ISHAG
      real :: ASBAR
      real :: ASTPAR
      real :: PREM
      real :: TREES
    end subroutine ASSPTN_IFACE
    subroutine SPRTHT_IFACE(VAR,ISPC,SI,IAG,HTSPRT)
      implicit none
      character(len=2) :: VAR
      integer :: ISPC
      real :: SI
      integer :: IAG
      real :: HTSPRT
    end subroutine SPRTHT_IFACE
  end interface

  procedure(ESSPRT_ARGS4_IFACE), pointer :: ESSPRT_ARGS4_IMPL => null()
  procedure(ESSPRT_ARGS5_IFACE), pointer :: ESSPRT_ARGS5_IMPL => null()
  procedure(ESASID_IFACE), pointer :: ESASID_IMPL => null()
  procedure(NSPREC_IFACE), pointer :: NSPREC_IMPL => null()
  procedure(ASSPTN_IFACE), pointer :: ASSPTN_IMPL => null()
  procedure(SPRTHT_IFACE), pointer :: SPRTHT_IMPL => null()

  interface ESSPRT
    module procedure ESSPRT_ARGS4
    module procedure ESSPRT_ARGS5
  end interface

contains

  subroutine ESSPRT_ARGS4_BIND(IMPL)
    procedure(ESSPRT_ARGS4_IFACE) :: IMPL
    ESSPRT_ARGS4_IMPL => IMPL
  end subroutine ESSPRT_ARGS4_BIND

  subroutine ESSPRT_ARGS4(VAR,ISPC,PREM,DSTMP)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    character(len=2) :: VAR
    integer :: ISPC
    real :: PREM
    real :: DSTMP
    if (.not.associated(ESSPRT_ARGS4_IMPL)) call DISPATCH_UNBOUND('ESSPRT')
    call ESSPRT_ARGS4_IMPL(VAR,ISPC,PREM,DSTMP)
  end subroutine ESSPRT_ARGS4

  subroutine ESSPRT_ARGS5_BIND(IMPL)
    procedure(ESSPRT_ARGS5_IFACE) :: IMPL
    ESSPRT_ARGS5_IMPL => IMPL
  end subroutine ESSPRT_ARGS5_BIND

  subroutine ESSPRT_ARGS5(VAR,ISPC,NSPT,PREM,DSTMP)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    character(len=2) :: VAR
    integer :: ISPC
    integer :: NSPT
    real :: PREM
    real :: DSTMP
    if (.not.associated(ESSPRT_ARGS5_IMPL)) call DISPATCH_UNBOUND('ESSPRT')
    call ESSPRT_ARGS5_IMPL(VAR,ISPC,NSPT,PREM,DSTMP)
  end subroutine ESSPRT_ARGS5

  subroutine ESASID_BIND(IMPL)
    procedure(ESASID_IFACE) :: IMPL
    ESASID_IMPL => IMPL
  end subroutine ESASID_BIND

  subroutine ESASID(VAR,INDXAS)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    character(len=2) :: VAR
    integer :: INDXAS
    if (.not.associated(ESASID_IMPL)) call DISPATCH_UNBOUND('ESASID')
    call ESASID_IMPL(VAR,INDXAS)
  end subroutine ESASID

  subroutine NSPREC_BIND(IMPL)
    procedure(NSPREC_IFACE) :: IMPL
    NSPREC_IMPL => IMPL
  end subroutine NSPREC_BIND

  subroutine NSPREC(VAR,ISPC,NMSPRC,DSTMP)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    character(len=2) :: VAR
    integer :: ISPC
    integer :: NMSPRC
    real :: DSTMP
    if (.not.associated(NSPREC_IMPL)) call DISPATCH_UNBOUND('NSPREC')
    call NSPREC_IMPL(VAR,ISPC,NMSPRC,DSTMP)
  end subroutine NSPREC

  subroutine ASSPTN_BIND(IMPL)
    procedure(ASSPTN_IFACE) :: IMPL
    ASSPTN_IMPL => IMPL
  end subroutine ASSPTN_BIND

  subroutine ASSPTN(ISHAG,ASBAR,ASTPAR,PREM,TREES)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: ISHAG
    real :: ASBAR
    real :: ASTPAR
    real :: PREM
    real :: TREES
    if (.not.associated(ASSPTN_IMPL)) call DISPATCH_UNBOUND('ASSPTN')
    call ASSPTN_IMPL(ISHAG,ASBAR,ASTPAR,PREM,TREES)
  end subroutine ASSPTN

  subroutine SPRTHT_BIND(IMPL)
    procedure(SPRTHT_IFACE) :: IMPL
    SPRTHT_IMPL => IMPL
  end subroutine SPRTHT_BIND

  subroutine SPRTHT(VAR,ISPC,SI,IAG,HTSPRT)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    character(len=2) :: VAR
    integer :: ISPC
    real :: SI
    integer :: IAG
    real :: HTSPRT
    if (.not.associated(SPRTHT_IMPL)) call DISPATCH_UNBOUND('SPRTHT')
    call SPRTHT_IMPL(VAR,ISPC,SI,IAG,HTSPRT)
  end subroutine SPRTHT

end module ESSPRT_MOD
