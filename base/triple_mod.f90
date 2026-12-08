!=========================================!
!   Partition tree records into triples   !
!=========================================!
! BASE $Id$
! Checked home of TRIPLE (MOD13e). Internal callers import it from this module,
! so the compiler checks its arguments; base/triple.f90 keeps the legacy
! external procedure.
module TRIPLE_MOD
  implicit none
  private
  public :: TRIPLE

contains

  subroutine TRIPLE
    use EXBM_MOD, only: BMTRIP
    use FMTRIP_MOD, only: FMTRIP
    use EXORGANON_MOD, only: ORGTRIP
    use EXRD_MOD, only: RDTRIP
    use EXMIST_MOD, only: MISGET, MISPUT
    use DMMOVE_MOD, only: DMCOPY
    use EXBRUS_MOD, only: BRTRIP
    use SVTRIP_MOD, only: SVTRIP
    use ESTREE_MOD, only: IESTAT
    use STDSTK_MOD, only: NBFDEF, NCFDEF, PDBH, PHT, PMRBFV, PMRCFV, PTOCFV, PSCFV
    use ARRAYS_MOD, only: ABIRTH, BFV, CFV, CRWDTH, DEFECT, HT, HT2TD, ICR, IDTREE, IMC, ISP, &
         &ISPECL, ITRE, ITRUNC, KUTKOD, LBIRTH, NORMHT, OLDPCT, PCT, PROB, WK1, WK2, WK3, ZRAND, &
         &MCFV, SCFV, CULL, DECAYCD, WDLDSTEM, ABVGRD_BIO, MERCH_BIO, CUBSAW_BIO, ABVGRD_CARB, &
         &MERCH_CARB, CUBSAW_CARB, CARB_FRAC, FOLI_BIO, FOLI_CARB
    use CONTRL_MOD, only: ITRN, TRM
    implicit none

    !  **TRIPLE** PARTITIONS EACH TREE RECORD INTO THREE RECORDS.
    !  EACH OF THE TRIPLES HAS BEEN ASSIGNED A DIAMETER GROWTH IN
    !  **DGDRIV** (TREES WITH LESS THAN 4.5 INCH DBH ARE ASSIGNED
    !  DIAMETER GROWTH IN REGENT).  DBH IS ALSO TRIPPLED IN **DGDRIV**.
    !  NOW, OTHER TREE ATTRIBUTES ARE COPIED TO THE TRIPLES.

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    integer :: I,ITFN,IDMR
    real    :: WEIGHT

    ! LOOP THROUGH ALL TREE RECORDS

    do I = 1,ITRN

       !  THE WEIGHT FOR THE SECOND TRIPLE IS 0.25.

       WEIGHT = 0.25
       ITFN = ITRN+2*I-1

       !  ADJUST THE VISULIZATION FOR RECORD TRIPLING

       call SVTRIP (I,ITFN)

       !  RETURN HERE FOR THIRD TRIPLE.

       10 continue
       BFV(ITFN) = BFV(I)
       CFV(ITFN) = CFV(I)
       MCFV(ITFN) = MCFV(I)
       SCFV(ITFN) = SCFV(I)
       PTOCFV(ITFN) = PTOCFV(I)
       PMRBFV(ITFN) = PMRBFV(I)
       PMRCFV(ITFN) = PMRCFV(I)
       PSCFV(ITFN) = PSCFV(I)
       PDBH(ITFN) = PDBH(I)
       PHT(ITFN) = PHT(I)
       NCFDEF(ITFN) = NCFDEF(I)
       NBFDEF(ITFN) = NBFDEF(I)
       HT(ITFN) = HT(I)
       OLDPCT(ITFN) = OLDPCT(I)
       PCT(ITFN) = PCT(I)
       PROB(ITFN) = PROB(I)*WEIGHT
       WK1(ITFN) = WK1(I)
       WK2(ITFN) = WK2(I)*WEIGHT
       WK3(ITFN) = WK3(I)
       ICR(ITFN) = ICR(I)
       IMC(ITFN) = IMC(I)
       ISP(ITFN) = ISP(I)
       ITRE(ITFN) = ITRE(I)
       ITRUNC(ITFN) = ITRUNC(I)
       NORMHT(ITFN) = NORMHT(I)
       KUTKOD(ITFN) = KUTKOD(I)
       DEFECT(ITFN) = DEFECT(I)
       ISPECL(ITFN) = ISPECL(I)
       IESTAT(ITFN) = IESTAT(I)
       ABIRTH(ITFN) = ABIRTH(I)
       LBIRTH(ITFN) = LBIRTH(I)
       IDTREE(ITFN) = IDTREE(I)
       ZRAND(ITFN) = ZRAND(I)
       CRWDTH(ITFN) = CRWDTH(I)
       HT2TD(ITFN,1) = HT2TD(I,1)
       HT2TD(ITFN,2) = HT2TD(I,2)
       CULL(ITFN) = CULL(I)
       DECAYCD(ITFN) = DECAYCD(I)
       WDLDSTEM(ITFN) = WDLDSTEM(I)
       ABVGRD_BIO(ITFN) = ABVGRD_BIO(I)
       MERCH_BIO(ITFN) = MERCH_BIO(I)
       CUBSAW_BIO(ITFN) = CUBSAW_BIO(I)
       FOLI_BIO(ITFN) = FOLI_BIO(I)
       ABVGRD_CARB(ITFN) = ABVGRD_CARB(I)
       MERCH_CARB(ITFN) = MERCH_CARB(I)
       CUBSAW_CARB(ITFN) = CUBSAW_CARB(I)
       FOLI_CARB(ITFN) = FOLI_CARB(I)
       CARB_FRAC(ITFN) = CARB_FRAC(I)

       !  START ORGANON

       call ORGTRIP(I,ITFN)

       !  END ORGANON

       !     GET MISTLETOE RATING FROM POSITION I AND PUT IT AT POSITION ITFN.

       call MISGET(I,IDMR)
       call MISPUT(ITFN,IDMR)
       call DMCOPY(I,ITFN)

       call RDTRIP (ITFN,I,WEIGHT)
       call BRTRIP (ITFN,I,WEIGHT)
       call BMTRIP (ITFN,I,WEIGHT)
       call FMTRIP (ITFN,I,WEIGHT)
       if (WEIGHT.lt.0.2) go to 20

       !  REASSIGN WEIGHT AND ITFN FOR THIRD TRIPLE.

       WEIGHT = 0.15
       ITFN = ITFN+1
       go to 10

       !  ALL ATTRIBUTES FOR EACH TRIPLE HAVE BEEN ASSIGNED.  ADJUST
       !  THE PROB AND WK2 (MORTALITY) FOR THE ORIGINAL RECORD.

       20 continue
       WK2(I) = WK2(I)*.6
       PROB(I) = PROB(I)*0.60

       !     CALL WESTERN ROOT DISEASE MODEL VER. 3.0 SUBROUTINE TO TRIPLE
       !     THE WESTERN ROOT DISEASE TREELIST

       call RDTRIP (ITFN,I,0.6)

       !     CALL BLISTER RUST SUBROUTINE TO TRIPLE BLISTER RUST TREELIST.

       call BRTRIP (ITFN,I,0.6)

       !     CALL BEETLE MODEL TO TRIPLE BEETLE MODEL PARAMETERS

       call BMTRIP (ITFN,I,0.6)

       !     CALL FIRE MODEL TO TRIPLE ITS PARAMETERS

       call FMTRIP (ITFN,I,0.6)
       30 continue
    end do

    !  UPDATE MULTIPLIER WHICH INFLATES PROB FOR SAMPLE TREE DISPLAY.

    TRM = TRM*0.6
    return
  end subroutine TRIPLE

end module TRIPLE_MOD
