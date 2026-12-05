!=============================================!
!   fire/base : species fire and snag tables  !
!=============================================!
! FIRE-BASE $Id$
! One species row of the tables that FMVINIT sets (SP23). A converted
! FMVINIT_XX computes each row with FMVINIT_XX_SPECIES and stores it. The fire
! and snag donors in COMPONENT_CONFIG_MOD compute donor rows the same way.
module FMSPECIES_MOD
  use FMCOM_MOD, only: ALLDWN, DECAYX, DKRCLS, FALLX, HTX, LEAFLF, PSOFT, TFALL, V2T
  use FMFCOM_MOD, only: LSW
  implicit none
  private

  ! The fire fields describe crown and woody fuel: wood density (V2T),
  ! foliage lifespan, crown-component fall times, down-wood decay class and
  ! the softwood flag. The snag fields set fall, decay and height loss.
  type, public :: FIRE_SPECIES_ROW
    real :: V2T = 0.0
    real :: LEAFLF = 0.0
    real :: TFALL(0:5) = 0.0
    integer :: DKRCLS = 0
    logical :: LSW = .false.
    real :: ALLDWN = 0.0
    real :: DECAYX = 0.0
    real :: FALLX = 0.0
    real :: HTX(4) = 0.0
    real :: PSOFT = 0.0
  end type FIRE_SPECIES_ROW

  public :: LOAD_FIRE_SPECIES_ROW, STORE_FIRE_SPECIES_ROW, STORE_FIRE_FIELDS, STORE_SNAG_FIELDS

contains

  function LOAD_FIRE_SPECIES_ROW(I) result(ROW)
    integer, intent(in) :: I
    type(FIRE_SPECIES_ROW) :: ROW

    ! Start from the stored values, so a field that the initializer leaves
    ! unset for a species keeps its previous value, as it did in place.
    ROW%V2T = V2T(I)
    ROW%LEAFLF = LEAFLF(I)
    ROW%TFALL = TFALL(I,:)
    ROW%DKRCLS = DKRCLS(I)
    ROW%LSW = LSW(I)
    ROW%ALLDWN = ALLDWN(I)
    ROW%DECAYX = DECAYX(I)
    ROW%FALLX = FALLX(I)
    ROW%HTX = HTX(I,:)
    ROW%PSOFT = PSOFT(I)
  end function LOAD_FIRE_SPECIES_ROW

  subroutine STORE_FIRE_SPECIES_ROW(I,ROW)
    integer, intent(in) :: I
    type(FIRE_SPECIES_ROW), intent(in) :: ROW

    call STORE_FIRE_FIELDS(I,ROW)
    call STORE_SNAG_FIELDS(I,ROW)
  end subroutine STORE_FIRE_SPECIES_ROW

  subroutine STORE_FIRE_FIELDS(I,ROW)
    integer, intent(in) :: I
    type(FIRE_SPECIES_ROW), intent(in) :: ROW

    V2T(I) = ROW%V2T
    LEAFLF(I) = ROW%LEAFLF
    TFALL(I,:) = ROW%TFALL
    DKRCLS(I) = ROW%DKRCLS
    LSW(I) = ROW%LSW
  end subroutine STORE_FIRE_FIELDS

  subroutine STORE_SNAG_FIELDS(I,ROW)
    integer, intent(in) :: I
    type(FIRE_SPECIES_ROW), intent(in) :: ROW

    ALLDWN(I) = ROW%ALLDWN
    DECAYX(I) = ROW%DECAYX
    FALLX(I) = ROW%FALLX
    HTX(I,:) = ROW%HTX
    PSOFT(I) = ROW%PSOFT
  end subroutine STORE_SNAG_FIELDS

end module FMSPECIES_MOD
