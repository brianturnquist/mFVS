!====================!
!   vcovr : cvcbms   !
!====================!
! VCOVR $Id$
! Checked home of CVCBMS (SP08 + MOD14). Internal callers import it from this
! module, so the compiler checks their arguments; vcovr/cvcbms.f90 keeps the
! legacy external procedure.
module CVCBMS_MOD
  implicit none
  private
  public :: CVCBMS

contains

  subroutine CVCBMS (LTHIN)
    use CVMAPSP_MOD, only: CVMAPSP
    use DBCHK_MOD, only: DBCHK
    use CVCOM_MOD, only: COVOPT, TRFBMS
    use ARRAYS_MOD, only: DBH, DG, HT, ICR, ISP, ITRE
    use PLOT_MOD, only: FINT, OLDTPA, ORMSQD, RMSQD, TPROB
    use CONTRL_MOD, only: LFIRE, ICYC, ITRN, JOSTND, IY
    implicit none

    !  **CVCBMS** COMPUTES FOLIAGE BIOMASS FOR INDIVIDUAL TREES.

    !  FOLIAGE BIOMASS RELATIONSHIPS ARE DOCUMENTED IN :
    !  MOEUR, MELINDA. 1981. CROWN WIDTH AND FOLIAGE WEIGHT OF NORTHERN
    !       ROCKY MOUNTAIN CONIFERS.  USDA FOR. SERV. RES. PAP. INT-283.

    !  MODEL OPTIONS CONTROLLED BY PARAMETER 'COVOPT' ON THE COVER
    !  KEYWORD ARE FOR DATA SETS WITH INDIVIDUAL TREE AGE
    !  RECORDED (COVOPT=1), OR WITHOUT AGE (COVOPT=2).
    !  DEFAULT IS COVOPT = 2.

    !  VARIABLE DEFINITIONS

    !  AGE         -- TREE AGE
    !  BINT11(MAXSP)-- ARRAY OF INTERCEPTS FOR FOLIAGE BIOMASS FUNCTION
    !                 FOR TREES LESS THAN 3.5 INCHES, MODEL 1
    !  BCL11(MAXSP)-- ARRAY OF COEFFICIENTS FOR CROWN LENGTH TERM FOR TREES
    !                 LESS THAN 3.5 INCHES, MODEL 1
    !  BINT12(MAXSP)-- ARRAY OF INTERCEPTS FOR TREES LESS THAN 3.5 INCHES,
    !                 MODEL 2
    !  BCL12(MAXSP)-- ARRAY OF COEFFICIENTS FOR CROWN LENGTH TERM FOR
    !                 TREES .LT. 3.5 INCHES, MODEL 2
    !  BINT2(MAXSP)-- ARRAY OF INTERCEPTS FOR FOLIAGE BIOMASS FUNCTION
    !                 FOR TREES 3.5 INCHES AND LARGER, MODELS 1 AND 2
    !  CL          -- CROWN LENGTH
    !  COVOPT      -- EQUATION OPTION NUMBER
    !  D           -- TREE DBH
    !  DDS         -- DELTA DIAMETER SQUARED (CHANGE IN SQUARED DIAMETER)
    !  H           -- TREE HEIGHT
    !  RD          -- RELATIVE DIAMETER
    !  RMSD        -- ROOT MEAN SQUARE DIAMETER
    !  TPA         -- TREES PER ACRE
    !  TRFBMS(MAXTRE)-- PREDICTED FOLIAGE BIOMASS IN POUNDS

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    logical :: LTHIN,DEBUG
    integer :: I,ISPI,IICR
    integer :: MAPISP(49)
    real    :: RMSD,TPA,ALNTPA,D,H,CL,RD,DDS,AGE
    real    :: BINT11(11),BCL11(11)
    real    :: BINT12(11),BCL12(11)
    real    :: BINT2(11)

    !  DATA STATEMENTS

    data BINT11 /-2.15894, -5.02156, -2.30430, -2.78090,&
         &-4.22701, -2.64034, -3.38394, -3.30673,&
         &-2.03919, -3.02050, -2.81317 /,&
         &BCL11 /  1.48969, 2.31835, 1.52896, 1.90272,&
         &2.22534, 1.69973, 1.96060, 2.27613,&
         &1.64942, 1.88712, 1.47513 /
    data BINT12 /-1.94951, -4.73762, -2.05828, -2.43200,&
         &-4.17456, -2.24876, -3.13488, -2.93508,&
         &-1.60998, -2.74410, -2.63387 /,&
         &BCL12 /  1.22023, 1.98479, 1.25837, 1.60270,&
         &2.00749, 1.37600, 1.62368, 1.96125,&
         &1.32649, 1.58171, 1.35092 /
    data BINT2 /2.666072, 1.756537, 2.705866, 3.115084,&
         &2.654572, 3.059351, 2.622505, 3.300852,&
         &3.060169, 2.452492, 2.622505 /

    !  MAP VARIANT SPECIES = ORIGINAL 11 SPECIES (TABLES IN **CVMAPSP**)

    call CVMAPSP (MAPISP)

    !  CHECK FOR DEBUG.

    call DBCHK(DEBUG,'CVCBMS',6,ICYC)
    if (DEBUG) write (JOSTND,9000) ICYC
    9000 format (/'**IN CVCBMS - CYCLE = ',I2/'        I      ISPI',&
         &'         D         H        CL       AGE       TPA',&
         &'        RD       DDS    TRFBMS')

    !  RETURN IF NOTREES OPTION IN EFFECT.

    if (ITRN .gt.0) go to 2
    if (DEBUG) write (JOSTND,9001) ITRN
    9001 format ('ITRN =', I5,' : NOTREES : RETURN TO **CVCNOP**')
    return
    2 continue

    !  USE PRE-THIN/FIRE DENSITY STATISTICS IF A THINNING OR FIRE
    !  HAS JUST OCCURRED.

    RMSD = RMSQD
    TPA = TPROB
    if ((LTHIN.or.LFIRE).and.(ORMSQD.gt.0.))RMSD = ORMSQD
    if ((LTHIN.or.LFIRE).and.(OLDTPA.gt.0.))TPA = OLDTPA
    ALNTPA = ALOG(TPA)

    !  ENTER TREE LOOP

    do I = 1,ITRN
       ISPI = MAPISP(ISP(I))
       D = DBH(I)
       H = HT(I)
       IICR = ICR(I)
       CL = FLOAT(IICR)*H/100.
       RD = D/RMSD
       DDS = (2*D*DG(I) + DG(I)**2)/FINT
       if (DDS .lt..0001) DDS = .0001

       !  COMPUTE TREE AGE

       AGE = FLOAT (ITRE(I) + IY(ICYC+1) - IY(1))

       !  BRANCH ON MODEL OPTION.  (THIS OPTION NOT CURRENTLY USED, BECAUSE
       !  PROGNOSIS DOES NOT CARRY TREE AGES.)

       !  COVOPT = 1  GO TO FOLIAGE WEIGHT FUNCTIONS CONTAINING AGE
       !              AS AN INDEPENDENT VARIABLE
       !  COVOPT = 2  GO TO FOLIAGE WEIGHT FUNCTIONS CONTAINING DELTA
       !              DIAMETER SQUARED (DDS) FOR TREES .GE. 3.5 INCHES,
       !              AND HEIGHT FOR TREES .LT. 3.5 INCHES IN PLACE OF
       !              AGE AS INDEPENDENT VARIABLES

       go to (5, 15),COVOPT

       !          MODEL OPTION 1     (USES TREE AGE)

       !  BRANCH ON DBH

       5 if (D .lt.3.5) go to 10

       !  COMPUTE FOLIAGE BIOMASS FOR TREES 3.5 INCHES AND LARGER

       TRFBMS(I) = EXP (BINT2(ISPI) + 2.086241*ALOG(D) - 1.077047*ALOG(H)&
            &+ 0.690825*ALOG(CL) - 0.308847*ALOG(AGE) - 0.142069&
            &*ALNTPA + 0.399244*ALOG(RD))

       !  CORRECT ESTIMATE FOR NEGATIVE BIAS.
       !  BIAS ADJUSTMENT = EXP(.5*MSE) = EXP(.5*.13301)

       TRFBMS(I) = TRFBMS(I)*1.06877
       go to 100

       !  COMPUTE FOLIAGE BIOMASS FOR TREES LESS THAN 3.5 INCHES

       10 TRFBMS(I) = EXP (BINT11(ISPI) + 0.22823*ALOG(AGE)&
            &+ BCL11(ISPI)*ALOG(CL) - 0.13550*ALNTPA)

       !  CORRECT ESTIMATE FOR NEGATIVE BIAS
       !  BIAS ADJUSTMENT = EXP(.5*MSE) = EXP(.5*.23751)

       TRFBMS(I) = TRFBMS(I)*1.12609
       go to 100

       !          MODEL OPTION 2     (USES DDS)

       !  BRANCH ON DBH

       15 if (D .lt.3.5) go to 20

       !  COMPUTE FOLIAGE BIOMASS FOR TREES 3.5 INCHES AND LARGER

       TRFBMS(I) = EXP (BINT2(ISPI) + 1.468547*ALOG(D) +&
            &0.308847*ALOG(DDS) - 1.077047*ALOG(H)&
            &+ 0.690825*ALOG(CL) - 0.142096*ALNTPA&
            &+ 0.399244*ALOG(RD))

       !  NO NEGATIVE BIAS CORRECTION APPLIED, BECAUSE THERE IS
       !  NO ESTIMATE OF MSE FOR THIS EQUATION.

       go to 100

       !  COMPUTE FOLIAGE BIOMASS FOR TREES LESS THAN 3.5 INCHES

       20 TRFBMS(I) = EXP (BINT12(ISPI) + BCL12(ISPI)*ALOG(CL)&
            &- 0.12975*ALNTPA + 0.40350*ALOG(H))

       !  CORRECT FOR NEGATIVE BIAS.
       !  BIAS ADJUSTMENT IS EXP(.5*MSE) = EXP (.5*.24759)

       TRFBMS(I) = TRFBMS(I) * 1.13178

       100 continue
       if (DEBUG) write (JOSTND,9002) I,ISPI,D,H,CL,AGE,TPA,RD,DDS,&
            &TRFBMS(I)
       9002 format (2I10,8F10.2)
       110 continue
    end do
    return
  end subroutine CVCBMS

end module CVCBMS_MOD
