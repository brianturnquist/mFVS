!================!
!   em : smdgf   !
!================!
! EM $Id$
! EM implementation of SMDGF (MOD12 + SP10), renamed SMDGF_EM. The EM BINDIMPL
! routine binds it to the dispatcher in dispatch/smdgf_mod.f90 when the
! program is loaded; callers use the dispatcher. The bodies are unchanged.
module SMDGF_EM_MOD
  use NATIVE_EXTENTS_MOD, only: MAXSP_TABLE => MAXSP_EM
  implicit none
  private
  public :: SMDGF_EM

contains

  subroutine SMDGF_EM(ISPC,H,CR,RD,SDIAM)
    implicit none

    !  THIS SUBROUTINE COMPUTES THE DIAMETER FOR SMALL TREES.  PREDICTIONS
    !  ARE BASED ON SPECIES, HEIGHT, CROWN RATIO, AND POINT CCF;
    !  CALLED FROM REGENT.

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    real    :: SDHTCR(MAXSP),SDHPCF(MAXSP),SDCR(MAXSP),SDHL4(MAXSP)
    real    :: SDIAM,RD,CR,H,HLESS4,DLESS3
    integer :: ISPC

    !  SPECIES ORDER:
    !   1=WB,  2=WL,  3=DF,  4=LM,  5=LL,  6=RM,  7=LP,  8=ES,
    !   9=AF, 10=PP, 11=GA, 12=AS, 13=CW, 14=BA, 15=PW, 16=NC,
    !  17=PB, 18=OS, 19=OH

    !  SPECIES EXPANSION
    !  LM USES IE LM (ORIGINALLY FROM TT VARIANT)
    !  LL USES IE AF (ORIGINALLY FROM NI VARIANT)
    !  RM USES IE JU (ORIGINALLY FROM UT VARIANT)
    !  AS,PB USE IE AS (ORIGINALLY FROM UT VARIANT)
    !  GA,CW,BA,PW,NC,OH USE IE CO (ORIGINALLY FROM CR VARIANT)

    !  SDHTCR COEFFICIENTS WERE SCALED FOR SPECIES 1, 2, 4, 5,
    !  6,10, AND 11 TO MAINTAIN CONSISTENCY WITH **SMHTGF**;
    !  CR IS SCALED 0-100 (WRW--3/26/91).

    data SDHTCR(1:MAXSP_TABLE) /&
         &0.000231,  0.000231, -0.28654,       0.0,       0.0,      0.0,&
         &-0.41227,   0.04125, -0.15906,  0.000335,       0.0,      0.0,&
         &0.0,       0.0,      0.0,       0.0,       0.0, 0.000231,&
         &0.0/
    data SDHPCF(1:MAXSP_TABLE) /&
         &-0.00005,  -0.00005,  0.13469,       0.0,       0.0,      0.0,&
         &0.16944,   0.17486,  0.15323,  -0.00020,       0.0,      0.0,&
         &0.0,       0.0,      0.0,       0.0,       0.0, -0.00005,&
         &0.0/

    !  CROWN RATIO COEFFICIENTS WERE SCALED TO MAINTAIN CONSISTENCY
    !  WITH **SMHTGF**; CR IS SCALED 0-100 (WRW--3/26/91).

    data SDCR(1:MAXSP_TABLE) /&
         &0.001711,  0.001711, 0.002736,  0.001711,  0.001711, 0.003191,&
         &0.003191, -0.002371, 0.000000,  0.002621,       0.0,      0.0,&
         &0.0,       0.0,      0.0,       0.0,       0.0, 0.001711,&
         &0.0/
    data SDHL4(1:MAXSP_TABLE) /&
         &0.17023,   0.17023,  0.00036,   0.17023,   0.17023, -0.00220,&
         &-0.00220,  -0.00070,  0.00000,   0.15622,       0.0,      0.0,&
         &0.0,       0.0,      0.0,       0.0,       0.0,  0.17023,&
         &0.0/

    ! FOR DF,LP,ES,AF USE ALTERNATE DIAMETER MODEL.
    ! SDHTCR USED FOR CONSTANT COEFFICIENT
    ! SDHPCF USED FOR HEIGHT COEFFICIENT
    ! SDCR USED FOR CROWN RATIO COEFFICIENT
    ! SDHL4 USED FOR RELATIVE DENSITY COEFFICIENT (I.E. PCCF)

    if (ISPC.eq.3.or. ISPC.eq.7.or. ISPC.eq.8&
         &.or. ISPC.eq.9) then
       SDIAM = SDHTCR(ISPC) + SDHPCF(ISPC)*H + SDCR(ISPC)*CR&
            &+ SDHL4(ISPC)*RD
    else
       HLESS4 = H - 4.5
       DLESS3 = SDHTCR(ISPC)*HLESS4*CR&
            &+ SDHPCF(ISPC) * HLESS4 * RD&
            &+ SDCR(ISPC) * CR&
            &+ SDHL4(ISPC) * HLESS4
       SDIAM = DLESS3 + 0.3
    end if
    return
  end subroutine SMDGF_EM

end module SMDGF_EM_MOD
