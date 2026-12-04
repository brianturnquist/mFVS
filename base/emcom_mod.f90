!======================!
!   base : emcom_mod
!======================!
! EM habitat-type index used to set maximum SDI.
module EMCOM_MOD
  implicit none
  private

  public :: IEMTYP

  ! Variables
  integer :: IEMTYP

  !  VARIABLE DEFINITIONS:

  !    IEMTYP -- INDEX TO VALID HABITAT TYPE CODES FOR THE EM
  !              VARIANT.  SET IN **HABTYP, AND USED TO SET
  !              MAX SDI (SDIDEF ARRAY) IN *SITSET
end module EMCOM_MOD
