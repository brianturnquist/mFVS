!=======================!
!   base : calcom_mod
!=======================!
! Growth-model calibration limits and habitat coefficient indices.
module CALCOM_MOD
  implicit none
  private

  public :: ICRHAB, IRHHAB, ISPCCF, ISPDSQ, ISPFOR, ISPHAB, NCALHT, FNMIN, HGHCH, POTEN, REGCH, &
       &GMULT, REIN

  ! Variables
  integer :: ICRHAB,IRHHAB,ISPCCF,ISPDSQ,ISPFOR,ISPHAB,NCALHT

  real    :: FNMIN,HGHCH,POTEN,REGCH

  real    :: GMULT(2),REIN(2)

  !  DEFINITIONS OF VARIABLES IN 'CALCOM' COMMON BLOCK:

  !    FNMIN  -- MINIMUM DIA. GROWTH OBSERVATIONS PER SPECIES TO
  !              CALIBRATE LARGE TREE DIAMETER INCREMENT MODEL FOR
  !              LOCAL CONDITIONS - USED IN DGDRIV ROUTINES
  !     GMULT --
  !     HGHCH --
  !    ICRHAB --
  !    IRHHAB --
  !    ISPCCF --
  !    ISPDSQ --
  !    ISPFOR --
  !    ISPHAB --
  !    NCALHT -- MINIMUM NUMBER OF HEIGHT GROWHT OBSERVATIONS TO
  !              CALIBRATE THE SMALL TREE HEIGHT INCREMENT MODEL FOR
  !              LOCAL CONDITIONS - USED IN REGENT ROUTINES
  !     POTEN --
  !     REGCG --
  !      REIN --
end module CALCOM_MOD
