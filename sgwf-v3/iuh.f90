!-----------------------------------------------------------------------------
!
! IUH
!
! La subroutine IUH trasforma gli afflussi in deflussi attraverso lo 
! Ietogramma Unitatio Istataneo calcolato con la curva Tempo-Area di 
! ciascuna Unità geomorfologica
!
!-----------------------------------------------------------------------------

subroutine iuh(v, P, dim_dac, d, Ati, A, H, Q)

use iso_fortran_env
use sgwf_mod

implicit none

integer(int64), intent(IN) :: dim_dac
integer(int64), intent(IN) :: d(dim_dac), Ati(dim_dac)

real(real64), intent(IN) :: v
real(real64), intent(IN) :: P(k_db)  ! verificare se k_db o k_db+1
real(real64), intent(OUT) :: A(0:k_db*nr_sf)
real(real64), intent(OUT) :: H(k_db*nr_sf)
! real(real64), intent(INOUT) :: Q(k_db*nr_sf)
real(real64), intent(INOUT) :: Q(0:k_db*nr_sf)

integer(int64) :: cnt_tA,delta_tA   !, k, n

real(real64) :: Ab, Qn, t, H_sum   ! , A_max
real(real64) ::  At(dim_dac), tA(dim_dac), Pm3(k_db*nr_sf)   !, A(0:k_db), H(k_db)

! bisogna vedere se va bene k_db+1 contestaulemente a far partire il ciclo do da 0 invece che da 1

! BISOGNA VEDERE SE CONVIENTE TENERE IL NUMERO DI CELLE O CONVERTIRE 
! IN AREA. RIFLETTERE ANCHE SU INTERO E REALE


! IF (cnt_nd==cnt_nd_w .or. cnt_lk==cnt_lk_w) then
!    WRITE(6,*) ' ' 
!    WRITE(6,*) 'dentro IUH'
!    WRITE(6,*) 'prima '
!    WRITE(6,*) 'v = ',v
! END IF

delta_tt=delta_t/real(nr_sf)
tA=real(d)/v   ! d interno
At=real(Ati)*delta_x*delta_y    ! converto numero di celle in area espressa in m2
Ab=maxval(At)
H=0.0


! IF (cnt_nd==cnt_nd_w .or. cnt_lk==cnt_lk_w) then
!    WRITE(6,*) ' ' 
!    WRITE(6,*) 'dentro IUH'
!    WRITE(6,*) 'cnt_nd = ',cnt_nd
!    WRITE(6,*) 'v = ',v
!    WRITE(6,*) 'P = ',P
!    WRITE(6,*) 'dim_dac = ',dim_dac
!    WRITE(6,*) 'd = ',d
!    WRITE(6,*) 'Ati = ',Ati
!    WRITE(6,*) 'Ab = ',Ab
!    WRITE(6,*) 'delta_tt = ',delta_tt
! END IF

do k=1,k_db
   ! do kk=nr_sf*((k-1)-(k_isim-1))+1,nr_sf*(k-(k_isim-1))
   do kk=nr_sf*((k-1)-(k_isim-1))+1,nr_sf*(k-(k_isim-1))
   !do kk=1,k_db*nr_sf
!  IF (cnt_nd==cnt_nd_w) then
!    WRITE(6,*) 'P(k) = ',P(k)
!  END IF  
      Pm3(kk)=P(k)*Ab*delta_tt   ! moltiplicando P (m/s) per l'area del bacino (m3) e il delta_tt (s) si ottengono m3        
   end do
end do


! IF (cnt_nd==cnt_nd_w .or. cnt_lk==cnt_lk_w) then
!    WRITE(6,*) ' '
!    WRITE(6,*) 'tA = ',tA
!    WRITE(6,*) 'At = ',At
! !    WRITE(6,*) 'Pm3 = ',Pm3
! END IF


A(0)=0.0D0
! poiché la curva è monotona crescente il contatore potrebbe stare fuori 
! in questo modo dovrei ripartire da dove sono già arrivato per trovare
! la posizione di tA in cui devo interpolare
! do k=0,k_db-1
delta_tA=tA(1)
do kk=1,k_db*nr_sf  !!!!!!!!!!!!!!
   t=kk*delta_tt
   ! if (t <= tA(dim_dac)) then  
   ! WRITE(6,*) 'tA(cnt_tA), t =',tA(cnt_tA), t    
         !WRITE(6,*) 'tA(cnt_tA), t =',tA(cnt_tA), t 
      !cnt_tA=floor(delta_t/tA(1))   !!!!!!!!
      cnt_tA=floor(t/delta_tA) 
   if (cnt_tA < dim_dac) then   ! GM 29/04/2025 sosituisce if (t <= tA(dim_dac)) then
!WRITE(6,*) 'cnt_tA,dim_dac',cnt_tA,dim_dac

      ! A(k)=((t-tA(cnt_tA))/(tA(cnt_tA+1)-tA(cnt_tA))*(At(cnt_tA+1)-At(cnt_tA)))-At(cnt_tA)
      if (cnt_tA > 0) then
      !if (cnt_tA > 0 .and. cnt_tA <= dim_dac-1) then
      !WRITE(6,*) 'dentro if'
      A(kk)=At(cnt_tA)+((t-tA(cnt_tA))*(At(cnt_tA+1)-At(cnt_tA))/(tA(cnt_tA+1)-tA(cnt_tA)))
         ! IF (cnt_nd==cnt_nd_w) THEN
         !    WRITE(6,*) ' '
         !    WRITE(6,*) '----------------------------------'
         !    WRITE(6,*) 't, delta_tA = ',t,delta_tA
         !    WRITE(6,*) 'cnt_tA, At(cnt_tA) = ',cnt_tA, At(cnt_tA)
         !    WRITE(6,*)  'kk, A(kk) = ', kk, A(kk)
         ! END IF 
       else
       A(kk)=0.0D0+((t-0.0D0)*(At(cnt_tA+1)-0.0D0)/(tA(cnt_tA+1)-0.0D0))
       end if   
   else    
   !WRITE(6,*) 'dentro else'
      A(kk)=Ab
      ! IF (cnt_nd==cnt_nd_w) THEN
      !       WRITE(6,*) ' '
      !       WRITE(6,*) '----------------------------------'
      !       WRITE(6,*) 't, delta_tA = ',t,delta_tA            
      !       WRITE(6,*)  'kk, A(kk) = ', kk, A(kk)
      !    END IF 
   end if
end do
! A(k_db)=Ab



! instantaneous unit hydrograph

do kk=1,k_db*nr_sf
    H(kk) = 1/Ab*(A(kk)-A(kk-1))/delta_tt
end do

H_sum=sum(H)*delta_tt

if (dabs(H_sum-1.0D0)>1.0D-5) then
   write(6,*) ' '
   if (cnt_lk == 0) then
       write(6,*) 'dabs(H_sum-1.0)>1D-6 for surface flow, at node ', cnt_nd   
   end if
   if (cnt_lk == -1) then
       write(6,*) 'dabs(H_sum-1.0)>1D-6 for groundwater, at node ', cnt_nd   
   end if
   if (cnt_nd == 0) then
       write(6,*) 'dabs(H_sum-1.0)>1D-6 for surface, at link ', cnt_lk 
   end if 
   if (cnt_nd == -1) then
       write(6,*) 'dabs(H_sum-1.0)>1D-6 for groundwater at link ', cnt_lk   
   end if  
!    write(6,*) 'IUH_sum, dabs(H_sum-1.0)= ',H_sum,dabs(H_sum-1.0D0)
!    write(6,*)
!    write(6,*) 'H = ', H
!    stop
end if

! outflow discharge as given by the convolution integral

! Q(1)=0.0D0 ! initial condition
! do n=1,k_db*nr_sf
!     Qn=0.0D0
!     do m=1,n
!         ! Qn=Qn+P(m)*H(n-m+1)
!         Qn=Qn+Pm3(m)*H(n-m+1)
!     end do
!     Q(n+1)=Qn
! end do

Q(0)=0.0D0 ! initial condition
do n=1,k_db*nr_sf
    Qn=0.0D0
    do m=1,n
        ! Qn=Qn+P(m)*H(n-m+1)
        Qn=Qn+Pm3(m)*H(n-m+1)
    end do
    Q(n)=Qn
end do

! IF (cnt_nd==cnt_nd_w .or. cnt_lk==cnt_lk_w) then
!    WRITE(6,*) ' '
!    WRITE(6,*) 'A = ',A
!    WRITE(6,*) 'H = ',H
!    WRITE(6,*) 'H_sum = ',H_sum
!    WRITE(6,*) 'Q  in m3 s-1 = ',Q
! END IF

!Q=Q*Ab   ! moltiplicando Q ancora in m/s per l'area del bacino si ottiene la portata in m3/s
! Non serve perché Pm3_s è surface water in m3 s-1

end subroutine iuh