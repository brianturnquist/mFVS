!========================!
!   dispatch : fmvinit   !
!========================!
! DISPATCH $Id$
! Per-variant dispatcher for FMVINIT (SP11 + MOD14). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant table binds at selection. SP23 can then
! replace the species fire or snag table rows with mapped donor rows.
! Implementations: FMVINIT_AK (AK); FMVINIT_BASE (OP, PN, WC); FMVINIT_BC (BC);
! FMVINIT_BM (BM); FMVINIT_CA (CA, OC); FMVINIT_CI (CI); FMVINIT_CR (CR);
! FMVINIT_CS (CS); FMVINIT_EC (EC); FMVINIT_EM (EM); FMVINIT_IE (IE);
! FMVINIT_KT (KT); FMVINIT_LS (LS, ON); FMVINIT_NC (NC); FMVINIT_NE (NE);
! FMVINIT_SN (SN); FMVINIT_SO (SO); FMVINIT_TT (TT); FMVINIT_UT (UT);
! FMVINIT_WS (WS). dispatch/fmvinit_ext.f90 keeps the legacy external symbols
! (FMVINIT) for callers outside the model.
module FMVINIT_MOD
  use FMSPECIES_MOD, only: FIRE_SPECIES_ROW
  implicit none
  private

  public :: FMVINIT, FMVINIT_BIND, FMVINIT_SET_OVERRIDE

  public :: FMVINIT_IFACE

  abstract interface
    subroutine FMVINIT_IFACE()
      implicit none
    end subroutine FMVINIT_IFACE
  end interface

  ! Donor rows by base species. A row is stored only where USE is set, so
  ! species outside the run's active set keep the base initializer's values.
  type, public :: FMVINIT_OVERRIDE
    type(FIRE_SPECIES_ROW), allocatable :: FIRE(:), SNAGS(:)
    logical, allocatable :: FIRE_USE(:), SNAG_USE(:)
  end type FMVINIT_OVERRIDE

  procedure(FMVINIT_IFACE), pointer :: FMVINIT_IMPL => null()
  type(FMVINIT_OVERRIDE) :: ACTIVE_OVERRIDE

contains

  subroutine FMVINIT_BIND(IMPL)
    procedure(FMVINIT_IFACE) :: IMPL
    FMVINIT_IMPL => IMPL
  end subroutine FMVINIT_BIND

  subroutine FMVINIT_SET_OVERRIDE(OVERRIDE)
    type(FMVINIT_OVERRIDE), intent(in) :: OVERRIDE

    ! A successful run setup replaces the entire override, including when
    ! its caller chooses a new run with the default component.
    ACTIVE_OVERRIDE = OVERRIDE
  end subroutine FMVINIT_SET_OVERRIDE

  subroutine FMVINIT()
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    use FMSPECIES_MOD, only: STORE_FIRE_FIELDS, STORE_SNAG_FIELDS
    implicit none
    integer :: I
    if (.not.associated(FMVINIT_IMPL)) call DISPATCH_UNBOUND('FMVINIT')
    call FMVINIT_IMPL()

    ! Replace rows after the base initializer and before stand keywords,
    ! so SNAGFALL, FUELDCAY and similar keywords still apply afterwards.
    if (allocated(ACTIVE_OVERRIDE%FIRE)) then
       do I = 1,size(ACTIVE_OVERRIDE%FIRE)
          if (ACTIVE_OVERRIDE%FIRE_USE(I)) call STORE_FIRE_FIELDS(I,ACTIVE_OVERRIDE%FIRE(I))
       end do
    end if
    if (allocated(ACTIVE_OVERRIDE%SNAGS)) then
       do I = 1,size(ACTIVE_OVERRIDE%SNAGS)
          if (ACTIVE_OVERRIDE%SNAG_USE(I)) call STORE_SNAG_FIELDS(I,ACTIVE_OVERRIDE%SNAGS(I))
       end do
    end if
  end subroutine FMVINIT

end module FMVINIT_MOD
