!======================!
!   fire/ak : fmcrow   !
!======================!
! FIRE-AK $Id$
! AK implementation of FMCROW (SP11 + MOD14), renamed FMCROW_AK. The AK
! BINDIMPL routine binds it to the dispatcher in dispatch/fmcrow_mod.f90 when
! the program is loaded; callers use the dispatcher. The bodies are unchanged.
module FMCROW_AK_MOD
  use NATIVE_EXTENTS_MOD, only: MAXSP_TABLE => MAXSP_AK
  implicit none
  private
  public :: FMCROW_AK

contains

  subroutine FMCROW_AK
    use PCTILE_MOD, only: PCTILE
    use RDPSRT_MOD, only: RDPSRT
    use FMCROWW_MOD, only: FMCROWW
    use FMCROWE_MOD, only: FMCROWE
    use DBCHK_MOD, only: DBCHK
    use FMCOM_MOD, only: CROWNW, GROW, V2T
    use ARRAYS_MOD, only: DBH, HT, ICR, ISP, ITRUNC, PROB
    use CONTRL_MOD, only: ICYC, ITRN, JOSTND
    implicit none

    !     CALLED FROM: FMSDIT, FMPRUN
    !     CALLS        RDPSRT
    !                  PCTILE
    !  Purpose:
    !     This subroutine calculates CROWNW(tree,size), the weight of
    !     various sizes of crown material that is associated with each tree
    !     record in the current stand.  These weights depend on tree
    !     species, diameter, height, and crown ratio according to the
    !     relationships described in Brown & Johnston, 1976, 'Debris
    !     Prediction System', Fuel Science RWU 2104, which is itself
    !     based primarily on Res Paper INT-197.

    !     NOTE:  The allocation between crown size class 4 and 5 is
    !            somewhat arbitrary, with class 5 currently not receiving any.

    !  Local variable definitions:

    !     D;        Dbh
    !     H:        Height
    !     HPCT:     Height PerCenTile ranking of each tree list element
    !     HPOINT:   Height POINTer: specifies which tree list element has
    !               the tallest trees, next tallest, and so on.
    !     IC:       length of live Crown
    !     SP:       SPecies

    !  Common block variables and parameters:

    !.... Parameter include files.
    ! Common blocks
    include 'PRGPRM.f90'
    include 'FMPARM.f90'

    !.... Common include files.

    !.... Parameter statements.

    ! Variables
    logical :: DEBUG
    integer :: I,J,IC,ISPMAP(MAXSP),HPOINT(MAXTRE)
    integer :: ITR,SPIW,SPIE
    real    :: D,H,HPCT(MAXTRE),HP,SG,JUNK,XV(0:5)

    !     INDEX TO THE CROWN EQUATIONS USED BY THE WESTERN (FMCROWW) AND
    !     EASTERN (FMCROWE) CROWN EQUATION ROUTINES. EASTERN EQUATIONS ARE
    !     BASED ON LS-FFE; IN THE TABLE BELOW, A '-' IN THE
    !     "MAPS TO" COLUMN INDICATES A SPECIES THAT MAPS TO ITSELF

    !                                  MAPPPED TO
    !     I   SPECIES                  WEST   EAST

    !     1   pacific silver fir         4
    !     2   subalpine fir              1
    !     3   alaska-cedar               8
    !     4   tamarack                         10
    !     5   white spruce                      6
    !     6   Lutz's spruce                     6
    !     7   black spruce                      9
    !     8   sitka spruce              18
    !     9   lodgepole pine            11
    !    10   western redcedar           7
    !    11   western hemlock            6
    !    12   mountain hemlock          24
    !    13   other softwoods                   6
    !    14   alder species             23
    !    15   red alder                 23
    !    16   paper birch                      43
    !    17   Alaska birch                     43
    !    18   balsam poplar                    42
    !    19   quaking aspen                    41
    !    20   black cottonwood                 17
    !    21   willow species                   64
    !    22   Scouler's willow                 64
    !    23   other hardwoods                  17

    data ISPMAP(1:MAXSP_TABLE) / 4,  1, 8, 10,  6,  6,  9, 18, 11,  7,&
         &6, 24, 6, 23, 23, 43, 43, 42, 41, 17,&
         &64, 64, 17 /

    !     CHECK FOR DEBUG

    call DBCHK (DEBUG,'FMCROW',6,ICYC)
    if (DEBUG) write(JOSTND,7) ICYC,ITRN
    7 format(' ENTERING FMCROW CYCLE = ',I2,' ITRN=',I5)

    if (ITRN.eq.0) return

    !     YOU'LL NEED TO KNOW PERCENTILE HEIGHT OF EACH TREE.
    !     TO GET THIS, MAKE AN ARRAY THAT LISTS THE TREE LIST ELEMENTS
    !     IN DESCENDING ORDER BY THE HEIGHT OF EACH RECORD:

    call RDPSRT(ITRN,HT,HPOINT,.true.)

    !     NOW CALL PCTILE TO GET THE HEIGHT PERCENTILE OF EACH RECORD.
    !     NOTE THAT PCTILE ONLY WORKS IF YOU PASS IT THE DENSITY OF TREES IN
    !     EACH RECORD RATHER THAN THE HEIGHT OF THE RECORD. NOTE ALSO THAT
    !     ANY RECORDS WITH NO TREES WILL NONETHELESS COME BACK WITH THE
    !     PERCENTILE RANKING IMPLIED BY THEIR HEIGHT. SUCH RECORDS WILL NOT
    !     INFLUENCE THE PERCENTILE RANKING OF TREES IN OTHER RECORDS.

    call PCTILE (ITRN, HPOINT, PROB, HPCT, JUNK)

    do I = 1,ITRN

       !       INCREMENT GROW TO KEEP TRACK OF WHETHER THIS CROWN IS FREE
       !       TO GROW AFTER BEING BURNED IN A FIRE.  SKIP THE REST OF THE LOOP
       !       IF GROW IS STILL LESS THAN 1 AFTER THE INCREMENT.

       if (GROW(I) .lt.1) GROW(I) = GROW(I) + 1
       if (GROW(I) .lt.1) goto 999

       !       ARGUMENTS TO PASS

       SPIW = ISP(I)
       SPIE = ISPMAP(SPIW)

       D = DBH(I)
       H = HT(I)
       IC = ICR(I)
       ITR = ITRUNC(I)
       HP = HPCT(I)
       SG = V2T(SPIW)

       !       INITIALIZE ALL THE CANOPY COMPONENTS TO ZERO, AND SKIP THE REST
       !       OF THIS LOOP IF THE TREE HAS NO DIAMETER, HEIGHT, OR LIVE CROWN.

       do J = 0,5
          XV(J) = 0.0
       end do

       select case (SPIW)

          !         SPECIES THAT USE CROWN ROUTINE FOR THE EAST
       case (4:7,13,16:)
          call FMCROWE(SPIE,SPIW,D,H,IC,SG,XV)

          !         SPECIES THAT USE CROWN ROUTINE FOR THE WEST
       case default
          call FMCROWW(SPIE,D,H,ITR,IC,HP,SG,XV)
       end select

       !       COPY TEMPORARY VALUES TO FFE ARRAY

       do J = 0,5
          CROWNW(I,J) = XV(J)
          if (DEBUG) write(JOSTND,*) 'I=',I,' size=',J,&
               &' CROWNW=',CROWNW(I,J)
       end do

       999 continue
    end do

    return
  end subroutine FMCROW_AK

    !  PLACEHOLDER FOR UNUSED CALLS IN **FMCROWE**

    !      SUBROUTINE HTDBH(I10,I11,X10,X11,I12)
    !      IMPLICIT NONE

    !      INTEGER I10,I11,I12
    !      REAL    X10,X11

    !      I10 = 0
    !      I11 = 0
    !      I12 = 0

    !      X10 = 0.0
    !      X11 = 0.0

    !      RETURN
    !      END

end module FMCROW_AK_MOD
