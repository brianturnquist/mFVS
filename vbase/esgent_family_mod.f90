!============================!
!   Grow regenerated trees   !
!============================!
! All variants grow and summarize the same tree list in the same order.
! STRP scales the updated diameter when calculating DG. ESTB and AK
! scale the original DG. Only ESTB resets the diameter at the height
! cap. AK's old 0.95 diameter assignment was already commented out.
!
! Upstream provenance (USDAForestService/ForestVegetationSimulator).
! Last reconciled upstream commit: c2105365 (MRG01).
!   ESGENT_AK    ak/esgent.f    AK
!   ESGENT_ESTB  estb/esgent.f  CI, EM, IE, KT
!   ESGENT_STRP  strp/esgent.f  BC, BM, CA, CR, CS, EC, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS
module ESGENT_FAMILY_MOD
  implicit none
  private
  public :: ESGENT_FAMILY

contains

  subroutine ESGENT_FAMILY (ITRNIN)
    use VARCFG_MOD, only: CFG_VARIANTCD
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: ITRNIN

    select case (CFG_VARIANTCD)
    case ('AK')
      call GROW_REGENERATED_TREES(DG_FROM_DIAMETER=.false., RESET_DIAMETER=.false.)
    case ('CI','EM','IE','KT')
      call GROW_REGENERATED_TREES(DG_FROM_DIAMETER=.false., RESET_DIAMETER=.true.)
    case ('BC','BM','CA','CR','CS','EC','LS','NC','NE','OC','ON','OP','PN','SN','SO','TT','UT','WC','WS')
      call GROW_REGENERATED_TREES(DG_FROM_DIAMETER=.true., RESET_DIAMETER=.false.)
    case default
      call DISPATCH_UNBOUND('ESGENT_FAMILY')
    end select

  contains

    subroutine GROW_REGENERATED_TREES(DG_FROM_DIAMETER, RESET_DIAMETER)
      use DBCHK_MOD, only: DBCHK
      use SPESRT_MOD, only: SPESRT
      use REGENT_MOD, only: REGENT
      use ESCOMN_MOD, only: HHTMAX, SUMPI, SUMPX
      use ARRAYS_MOD, only: DBH, DG, HT, HTG, IMC, ISP, PROB, WK4
      use CONTRL_MOD, only: ICYC, IREC1, ITRN, JOSTND
      implicit none

      !     USES REGENT TO ADD HEIGHT INCREMENT TO REGENERATED TREES

      ! Common blocks
      include 'PRGPRM.f90'

      ! Variables
      logical, intent(in) :: DG_FROM_DIAMETER, RESET_DIAMETER
      integer :: I,N
      real    :: HTEMP
      logical :: DEBUG
      call DBCHK (DEBUG,'ESGENT',6,ICYC)

      if (DEBUG) write(JOSTND,10) ITRNIN,ITRN
      10 format('IN ESGENT: ITRNIN=',I5,'  ITRN=',I5)

      !     SET VALUE OF IREC1 TO POINT TO THE LAST LOCATION IN THE TREELIST.
      !     THEN CALL SPESRT TO RE-ESTABLISH THE SPECIES ORDER SORT.

      IREC1 = ITRN
      call SPESRT

      !     'GROW' TREES TO THE END OF THE CYCLE.  THEN SUMMARIZE HEIGHTS.

      call REGENT (.true.,ITRNIN)
      do I = ITRNIN,ITRN
         N = ISP(I)
         HTEMP = HT(I) +HTG(I)
         HTG(I) = HTG(I)*WK4(I)
         HT(I) = HT(I) +HTG(I)
         if (WK4(I).lt.1.0) then
            if (HT(I).lt.4.5) then
               DBH(I) = 0.1+0.001*(HT(I))
               DG(I) = 0.0
            else
               DBH(I) = DBH(I)*(HT(I)/HTEMP)
               if (DG_FROM_DIAMETER) then
                  DG(I) = DBH(I)*(HT(I)/HTEMP)
               else
                  DG(I) = DG(I)*(HT(I)/HTEMP)
               end if
            end if
         end if
         if (HT(I).gt.HHTMAX(N)) then
            HT(I) = HHTMAX(N)
            if (RESET_DIAMETER) DBH(I) = 2.95
         end if
         if (DEBUG) write(JOSTND,20) I,N,HT(I),HTG(I),DBH(I),DG(I),WK4(I)
         20 format('IN ESGENT: RECORD#',I5,'  SPECIES=',I3,'  HT=',F5.1,&
              &'  HTG=',F5.2,'  DBH=',F5.2,'  DG=',F5.2,'  WK4=',F5.3)
         if (IMC(I).ne.1) go to 100
         SUMPX(N) = SUMPX(N) +PROB(I)*HT(I)
         SUMPI(N) = SUMPI(N) +PROB(I)
         100 continue
      end do
      return
    end subroutine GROW_REGENERATED_TREES

  end subroutine ESGENT_FAMILY

end module ESGENT_FAMILY_MOD
