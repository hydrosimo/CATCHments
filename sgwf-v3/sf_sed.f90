!-----------------------------------------------------------------------------
!
! SF_SED
!
! Copy of SF (Surface Flow) with sediment transport coupled to the
! Muskingum-Cunge routing (see sed_mod.f90). Reads also input_sed.dat.
!
!-----------------------------------------------------------------------------

program sf_sed

use iso_fortran_env
use sgwf_mod
use sed_mod

implicit none

interface
  subroutine load_input
  use iso_fortran_env
  use sgwf_mod
  implicit none
  end subroutine
end interface

interface
  subroutine load_data
  use iso_fortran_env
  use sgwf_mod
  implicit none
  end subroutine
end interface

interface
  subroutine iuh(v, P, dim_dac, d, Ati, A, H, Q)
  use iso_fortran_env
  use sgwf_mod
  implicit none
  integer(int64), intent(IN) :: dim_dac
  integer(int64), intent(IN) :: d(dim_dac), Ati(dim_dac)
  real(real64), intent(IN) :: v
  real(real64), intent(IN) :: P(k_db)
  real(real64), intent(OUT) :: A(0:k_db*nr_sf)
  real(real64), intent(OUT) :: H(k_db*nr_sf)
  real(real64), intent(INOUT) :: Q(k_db*nr_sf)
  end subroutine
end interface

interface
  subroutine mc_sf(Wsn, b1sn, Psn, d1sn,   &
     &           rkS_sf_comp, eQ_sf_outflow, pendenza_l_link, &
     &           rL_ll_link, Q_sf_inflow,  &
     &           Q_sf_inflow_km1, qq_overland, Q_sf_outflow_km1, Q_sf_outflow)
  use iso_fortran_env
  use sgwf_mod
  implicit none
  real(real64), intent(IN) :: Wsn, b1sn, Psn, d1sn
  real(real64), intent(IN) :: rkS_sf_comp, eQ_sf_outflow
  real(real64), intent(IN) :: pendenza_l_link
  real(real64), intent(IN) :: rL_ll_link
  real(real64), intent(IN) :: Q_sf_inflow, Q_sf_inflow_km1, Q_sf_outflow_km1
  real(real64), intent(IN) :: qq_overland
  real(real64), intent(OUT) :: Q_sf_outflow
  end subroutine
end interface

interface
  subroutine save_flow
  use sgwf_mod
  implicit none
  end subroutine
end interface

! integer(int64) :: curr_lk
integer(int64) :: A_monte_outflow, A_basin
integer(int64), allocatable, dimension(:) :: qoi

real(real64) :: link_length   !, link_slope
real(real64) :: RA, Wsn_curr, Psn_curr
real(real64) :: b1_sn_c_curr, b2_sn_c_curr, d1_sn_c_curr, d2_sn_c_curr
real(real64) :: rk_Storage, rk_theta_up, rk_theta_low
real(real64) :: Cc, theta_r, rn
real(real64) :: Q_in_km1, Q_in_k, Q_out_km1, Q_out_k, qq
real(real64), allocatable, dimension(:) :: qo

real (real64) :: v_sf_curr, v_gwf_curr
real (real64) :: W_R0_sn_c_curr, P_R0_sn_c_curr
real (real64) :: rkS_sf_c_curr, eQ_sf_outflow_curr

! sediment
integer(int64) :: ic_s
real(real64) :: Qm_sed
real(real64), allocatable, dimension(:) :: Qs_in_v, Qs_lat_v, Qs_out_v

call cpu_time(start_time_tot)
call date_and_time(values = dt_start_tot)
write(6,*) ' '
write(6,*) ''//achar(27)//'[38;2;123;160;93mData are loading...'//achar(27)//'[0m'
call load_input()
call load_gmu()
call load_met()
call load_par()
call load_runoff()
call load_sed()
call sed_alloc()
allocate(Qs_in_v(nc_sed), Qs_lat_v(nc_sed), Qs_out_v(nc_sed))
write(6,*) ''//achar(27)//'[38;2;123;160;93m...completed'//achar(27)//'[0m'
write(6,*) ' '

allocate(qoi(n_link))
allocate(qo(n_link))

write(6,*) ' '
write(6,*) ''//achar(27)//'[38;2;123;160;93mIUH definition...'//achar(27)//'[0m'

! Sia ai nodi che hai link deve essere calcolato l'idrogramma derivante dalla trasformazione afflussi deflussi con l'IUH 
! Quello ai nodi viene propagato come portata in ingresso del link, quello dei link come portata laterale dei link
! si dovrebbe fare sia per il superficiale (sf) che per il subsuperficiale (gwf) avendo due velocità diverse di propagazione

cnt_perc=10
step=10

!write(6,*) ''
write(6, '(a)') ''//achar(27)//'[38;2;179;245;103mnodes...'//achar(27)//'[0m'

do cnt_nd=1,n_node    

! IF (cnt_nd==1 .or. cnt_nd==2) then
! IF (cnt_nd==cnt_nd_w) then
!     WRITE(6,*) ' '
! !    WRITE(6,*) 'cnt_nd = ',cnt_nd
! !    WRITE(6,*) 'node(cnt_nd)%surface_water = ',node(cnt_nd)%surface_water
! !    WRITE(6,*) 'node(cnt_nd)%d = ',node(cnt_nd)%d
! !    WRITE(6,*) 'node(cnt_nd)%A = ',node(cnt_nd)%A
!      WRITE(6,*) 'size(node(cnt_nd)%Q_hm_sf) =',size(node(cnt_nd)%Q_hm_sf)
!      WRITE(6,*) '(k_fsim-(k_isim-1))*nr_sf',(k_fsim-(k_isim-1))*nr_sf
!      WRITE(6,*) 'k_db =',k_db
! END IF

  if (maxval(node(cnt_nd)%A) == 0) then   ! Area expressed in numer of cells
    node(cnt_nd)%Q_hm_sf = 0.0D0
    node(cnt_nd)%Q_hm_gwf = 0.0D0
    WRITE(6,*) 'WARNING: distance-area curve not defined at node ', cnt_nd
  else 
    ! Le due righe sotto e la modifica alle chiamate sono state aggiunte da GM 09/06/2025
    ! In realtà per come è statp impostato la velocità può variare nello spazio ma non nel tempo
    ! per farla variare nel tempo bisognerebbe farla variare direttamente nella subroutine IUH   
    v_sf_curr=node_v_sf(cnt_nd,k)
    v_gwf_curr=node_v_gwf(cnt_nd,k)
    cnt_lk=0
    call iuh(v_sf_curr, node(cnt_nd)%surface_water, node(cnt_nd)%dim_dac, node(cnt_nd)%d, node(cnt_nd)%A, node(cnt_nd)%A_H_sf, node(cnt_nd)%IUH_sf, node(cnt_nd)%Q_hm_sf)
    cnt_lk=-1
    call iuh(v_gwf_curr, node(cnt_nd)%subsurface_water, node(cnt_nd)%dim_dac, node(cnt_nd)%d, node(cnt_nd)%A, node(cnt_nd)%A_H_gwf, node(cnt_nd)%IUH_gwf, node(cnt_nd)%Q_hm_gwf)
  end if
  

  ! Sostanzialmente quelli sotto sono gli idrogrammi ad ogni nodo. Sono dimensionati da 0 alla numero di intervalli considerato
  ! per MC che può essere maggiore di k_db nel caso i coefficienti motliplicativi nr_sf e nr_gwf siano maggiori di 1
  ! tra l'altro anche superificale e sotterraneo possono avere un numero di intervalli di calcolo differente
  
  ! bisogna valutare la condizione iniizale migliore, nell'originale c'è una relazione di N_celle che però adesso non ha più senso 
  node(cnt_nd)%Q_sf(0)=0.0D0  
    
  ! do kk=k_isim,k_fsim*nr_sf  ! bisogna pensare bene agli estremi del ciclo nelc aso in cui si voglia utilizzare un intervallo di tempo di simulazione inferiore al massimo
  do kk=1,k_db*nr_sf
      node(cnt_nd)%Q_sf(kk)=node(cnt_nd)%Q_hm_sf(kk)+node(cnt_nd)%Q_hm_gwf(kk)
  end do

  perc=real(cnt_nd)/real(n_node)
  if (floor(perc*100) >= cnt_perc) then   
      write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
      cnt_perc=cnt_perc+step       
  end if

end do

write(6, '(a)') ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
write(6,*) ''

cnt_perc=10
step=10

write(6, '(a)') ''//achar(27)//'[38;2;179;245;103mlinks...'//achar(27)//'[0m'

do cnt_lk=1,n_link

! WRITE(6,*) 'cnt_lk = ',cnt_lk

!  IF (cnt_lk==cnt_lk_w) then
!    WRITE(6,*) 'link(cnt_lk)%v_sf =', link(cnt_lk)%v_sf
!    WRITE(6,*) 'link(cnt_lk)%v_gwf =', link(cnt_lk)%v_gwf
! END IF

  if (maxval(link(cnt_lk)%A) == 0) then    ! Area expressed in number of cells
    link(cnt_lk)%Q_hm_sf = 0.0D0
    link(cnt_lk)%Q_hm_gwf = 0.0D0
    WRITE(6,*) 'WARNING: distance-area curve not defined at link ', cnt_lk
  else
  
!WRITE(6,*) 'cnt_lk = ',cnt_lk
    ! Le due righe sotto e la modifica alle chiamate sono state aggiunte da GM 09/06/2025
    ! In realtà per come è statp impostato la velocità può variare nello spazio ma non nel tempo
    ! per farla variare nel tempo bisognerebbe farla variare direttamente nella subroutine IUH
    v_sf_curr=link_v_sf(cnt_lk,k)
    v_gwf_curr=link_v_gwf(cnt_lk,k)
    cnt_nd=0
    call iuh(v_sf_curr, link(cnt_lk)%surface_water, link(cnt_lk)%dim_dac, link(cnt_lk)%d, link(cnt_lk)%A, link(cnt_lk)%A_H_sf, link(cnt_lk)%IUH_sf, link(cnt_lk)%Q_hm_sf) 
    ! call iuh(link(2)%v_sf, link(cnt_lk)%surface_water, link(cnt_lk)%dim_dac, link(cnt_lk)%d, link(cnt_lk)%A, link(cnt_lk)%A_H_sf, link(cnt_lk)%IUH_sf, link(cnt_lk)%Q_hm_sf) 
    !v_sf_tmp=link(curr_lk)%v_sf
    ! IF (cnt_lk==cnt_lk_w) then
    !    WRITE(6,*) 'v_sf_tmp =', v_sf_tmp
    !  END IF
    !call iuh(v_sf_tmp, link(cnt_lk)%surface_water, link(cnt_lk)%dim_dac, link(cnt_lk)%d, link(cnt_lk)%A, link(cnt_lk)%A_H_sf, link(cnt_lk)%IUH_sf, link(cnt_lk)%Q_hm_sf) 
    cnt_nd=-1
    call iuh(v_gwf_curr, link(cnt_lk)%subsurface_water, link(cnt_lk)%dim_dac, link(cnt_lk)%d, link(cnt_lk)%A, link(cnt_lk)%A_H_gwf, link(cnt_lk)%IUH_gwf, link(cnt_lk)%Q_hm_gwf)
    ! call iuh(link(2)%v_gwf, link(cnt_lk)%subsurface_water, link(cnt_lk)%dim_dac, link(cnt_lk)%d, link(cnt_lk)%A, link(cnt_lk)%A_H_gwf, link(cnt_lk)%IUH_gwf, link(cnt_lk)%Q_hm_gwf)
    ! v_gwf_tmp=link(curr_lk)%v_gwf
    ! IF (cnt_lk==cnt_lk_w) then
    !    WRITE(6,*) 'v_gwf_tmp =', v_gwf_tmp
    !  END IF
    ! call iuh(v_gwf_tmp, link(cnt_lk)%subsurface_water, link(cnt_lk)%dim_dac, link(cnt_lk)%d, link(cnt_lk)%A, link(cnt_lk)%A_H_gwf, link(cnt_lk)%IUH_gwf, link(cnt_lk)%Q_hm_gwf)
  end if
  ! necessari per la propagazione con MC in cui i link devono essere processati in ordine decrescente di quota iniziale

  qoi(cnt_lk)=link(cnt_lk)%id_link
  qo(cnt_lk)=node( link(cnt_lk)%id_start )%Z

! do kk=k_isim,k_fsim*nr_sf  ! bisogna pensare bene agli estremi del ciclo nel caso in cui si voglia utilizzare un intervallo di tempo di simulazione inferiore al massimo
  do kk=1,k_db*nr_sf
       link(cnt_lk)%qq_overland(kk)=(link(cnt_lk)%Q_hm_sf(kk)+link(cnt_lk)%Q_hm_gwf(kk))/link(cnt_lk)%length
  end do

  link(cnt_lk)%Q_out_sf(0)=0.0D0

  perc=real(cnt_lk)/real(n_link)
  if (floor(perc*100) >= cnt_perc) then   
      write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
      cnt_perc=cnt_perc+step       
  end if

end do

write(6, '(a)') ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
!write(6,*) ''
write(6,*) ''//achar(27)//'[38;2;123;160;93m...completed'//achar(27)//'[0m'


write(6,*) ''
write(6,*) ''//achar(27)//'[38;2;123;160;93mSorting links in ascending order...'//achar(27)//'[0m'
call qsort(n_link,qo,qoi)
write(6,*) ''//achar(27)//'[38;2;123;160;93m...completed'//achar(27)//'[0m'
write(6,*) ''

! WRITE(6,*) 'qoi = ',qoi

A_basin=(tw_pt( node( link( qoi(1) )%id_end )%id_twpt )%A_in+1)*delta_x*delta_y ! area dell'outlet del bacino

write(6,*) 'Outlet upslope area = ',A_basin
write(6,*) ' '

! SEDIMENT: hillslope production (MUSLE) from the surface runoff hydrographs
write(6,*) ''//achar(27)//'[38;2;123;160;93mHillslope sediment production...'//achar(27)//'[0m'
call sed_lateral()
write(6,*) ''//achar(27)//'[38;2;123;160;93m...completed'//achar(27)//'[0m'
write(6,*) ' '

write(6,*) ''//achar(27)//'[38;2;123;160;93mSurface Flow and sediment calculation...'//achar(27)//'[0m'

cnt_perc=10
step=10

! Propagazione avviene solo sui link e viene fatta su tutti i link contemporaneamente per ogni intervallo temporale
! In questo modo non dovrebbe essere (è) necessario porcessare i link in ordine decrescente
! Invece è necessario l'ordine decrescente!!!!!!!!!!!!!!
! E' necessario perché se i link non vengono processati in ordine decrescente può accadere che non propago tutto.
! fare prima il ciclo dei tempi e poi quello dei link o viceversa non dovrebbe cambiare l'onere coputazionale.
! fare pirma i tempi permette i giorno in cui si introdurrà la trattazione dei bacini edoreici di poter chiamare
! routine differenti in funzione della condizione. Ci potrebbero essere dei link che in certi momenti propagano
! e quindi vengono trattati con MC e in altri invece sono sommersi e vengono trattai come laghi.
do kk=1,nr_sf*(k_fsim-(k_isim-1))
  do cnt_lk=n_link,1,-1
    !  qoi è in ordine cresecente per cui se i link devono essere processati in ordine descrescente il ciclo do è da n_link a 1
    ! il link corrente è quello avente id nella posizione cnt_lnk del vettore qoi
    curr_lk=qoi(cnt_lk)   
    
! IF (kk == 1) then
!    WRITE(6,*) ' '
!    WRITE(6,*) 'curr_lk, node%Z = ',curr_lk, node( link(curr_lk)%id_start )%Z
! END IF

    ! Questi calcoli prima della call di MC verrebbero fatti una sola volta se il ciclo do dei tempi fosse dentro MC come nell'originale
    ! A_monte_outflow del nodo di inizio o di fine del link?  

    A_monte_outflow=tw_pt( node( link(curr_lk)%id_start )%id_twpt )%A_in

    ! CORREZIONE: A_monte_outflow e' in numero di celle, A_basin in m2. Prima RA=real(A_monte_outflow)/A_basin
    ! era piu' piccolo del rapporto tra le aree di un fattore delta_x*delta_y. Ora RA = rapporto tra aree (m2)
    RA=real(A_monte_outflow,real64)*delta_x*delta_y/real(A_basin,real64)

   ! Le righe sotto sono state aggiunte e modificate da GM 09/06/2025 per introdurre la possibilità di
   ! far variare i parametri nel tempo e nello spazio
    ! CORREZIONE: indice del link = curr_lk (id del link) e non cnt_lk (posizione nell'ordinamento per quota)
    W_R0_sn_c_curr=link_W_R0_sn_c(curr_lk,kk)
    P_R0_sn_c_curr=link_P_R0_sn_c(curr_lk,kk)
    b1_sn_c_curr=link_b1_sn_c(curr_lk,kk)
    b2_sn_c_curr=link_b2_sn_c(curr_lk,kk)
    d1_sn_c_curr=link_d1_sn_c(curr_lk,kk)
    d2_sn_c_curr=link_d2_sn_c(curr_lk,kk)
    rkS_sf_c_curr=link_rkS_sf_c(curr_lk,kk)
    eQ_sf_outflow_curr=link_eQ_sf_outflow(curr_lk,kk)

    Wsn_curr=W_R0_sn_c_curr*RA**(b2_sn_c_curr-b1_sn_c_curr)
    Psn_curr=P_R0_sn_c_curr*RA**(d2_sn_c_curr-d1_sn_c_curr)
       


! adesso essendo nella parte di parametri del file intput, per brevità li gestiamo come tutti gli altri parametri


    Q_in_km1=node( link(curr_lk)%id_start )%Q_sf(kk-1)
    !Q_out_km1=node( link(curr_lk)%id_end )%Q_sf(kk-1)
    Q_out_km1=link(curr_lk)%Q_out_sf(kk-1)
    Q_in_k=node( link(curr_lk)%id_start )%Q_sf(kk)
    if (kk>1) then
       qq=(link(curr_lk)%qq_overland(kk)+link(curr_lk)%qq_overland(kk-1))/2
    else
       qq=link(curr_lk)%qq_overland(kk)/2.0D0
    end if

! IF (curr_lk==cnt_lk_w) then 
! WRITE(6,*) ' '
! WRITE(6,*) 'kk,curr_lk = ',kk,curr_lk
! WRITE(6,*) 'Q_in_km1',Q_in_km1
! WRITE(6,*) 'Q_in_k',Q_in_k
! WRITE(6,*) 'link(curr_lk)%qq_overland(kk)',link(curr_lk)%qq_overland(kk)
! WRITE(6,*) 'Q_out_km1',Q_out_km1
! WRITE(6,*) ' '
! END IF

    ! link(curr_lk)%qq_overland(kk)=link(curr_lk)%qq_overland(kk)/link(curr_lk)%link_length

    call mc_sf(Wsn_curr, b1_sn_c_curr, Psn_curr, d1_sn_c_curr,   &
     &           rkS_sf_c_curr, eQ_sf_outflow_curr, link(curr_lk)%slope, &
     &           link(curr_lk)%length, Q_in_km1, Q_in_k, &
     &           qq, Q_out_km1, Q_out_k)

! IF (link(curr_lk)%id_end==cnt_nd_w) then 
! IF (curr_lk==cnt_lk_w) then 
! WRITE(6,*) ' '
! !WRITE(6,*) 'kk,curr_lk = ',kk,curr_lk
! WRITE(6,*)  'node( link(curr_lk)%id_end)%Q_sf(kk),Q_out_k',node( link(curr_lk)%id_end)%Q_sf(kk),Q_out_k
! END IF

    ! sovrapposizione degli idrogrammi per il nodo finale del link corrente
    link(curr_lk)%Q_out_sf(kk)=Q_out_k
    node( link(curr_lk)%id_end )%Q_sf(kk)=node( link(curr_lk)%id_end )%Q_sf(kk)+Q_out_k

    ! SEDIMENT: balance of the link for the current step, same hydraulic
    ! parameters used by mc_sf. Inflow = node at the start of the link,
    ! lateral input = MUSLE yield distributed with the surface runoff hydrograph.
    Qm_sed=0.5D0*(Q_in_k+Q_out_k)
    do ic_s=1,nc_sed
       Qs_in_v(ic_s)=node_Qs(kk,ic_s,link(curr_lk)%id_start)
       if (link_V(curr_lk)>0.0D0) then
          Qs_lat_v(ic_s)=link_Y(curr_lk)*1.0D3*f_hill(ic_s)* &
     &       (link(curr_lk)%Q_hm_sf(kk)+f_gwf_musle*link(curr_lk)%Q_hm_gwf(kk))/link_V(curr_lk)
       else
          Qs_lat_v(ic_s)=0.0D0
       end if
    end do
    call mc_sed(curr_lk, RA, Wsn_curr, b1_sn_c_curr, Psn_curr, d1_sn_c_curr, rkS_sf_c_curr, &
     &          link(curr_lk)%slope, link(curr_lk)%length, Qm_sed, delta_tt, &
     &          Qs_in_v, Qs_lat_v, Qs_out_v)
    link_Qs(kk,:,curr_lk)=Qs_out_v
    node_Qs(kk,:,link(curr_lk)%id_end)=node_Qs(kk,:,link(curr_lk)%id_end)+Qs_out_v

!IF (link(curr_lk)%id_end==cnt_nd_w) then 
! IF (curr_lk==cnt_lk_w) then 
! WRITE(6,*)  'link(curr_lk)%Q_out_sf(kk)',link(curr_lk)%Q_out_sf(kk)
! WRITE(6,*)  'node( link(curr_lk)%id_end )%Q_sf(kk)',node( link(curr_lk)%id_end )%Q_sf(kk)
! WRITE(6,*) '---------------------------------------------------------------'
! WRITE(6,*)  'node( link(curr_lk)%id_end )%Q_sf',node( link(curr_lk)%id_end )%Q_sf
! END IF

  end do

  perc=real(kk)/real(nr_sf*(k_fsim-(k_isim-1)))
  if (floor(perc*100) >= cnt_perc) then   
      write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
      cnt_perc=cnt_perc+step       
  end if

end do


write(6,*) ''//achar(27)//'[38;2;123;160;93m...completed'//achar(27)//'[0m'
write(6,*) ' '


write(6,*) ' '
write(6,*) ''//achar(27)//'[38;2;123;160;93mSaving results...'//achar(27)//'[0m'
call save_iuh()
call save_flow()
call sed_balance(link( qoi(1) )%id_end)
call save_sed()
write(6,*) ''//achar(27)//'[38;2;123;160;93m...completed'//achar(27)//'[0m'
write(6,*) ' '


call cpu_time(finish_time_tot)
call date_and_time(values = dt_end_tot)

elapsed_time_tot=finish_time_tot-start_time_tot
hours=elapsed_time_tot/sph
minutes=mod(elapsed_time_tot, sph)/ms
seconds=mod(minutes*ms, ms)
write(6,'(a,i4,a1,i3,a1,f6.2,a)') ''//achar(27)//'[38;2;10;156;253m Total elapsed time :', int(hours),'h',int(minutes),'m', &
    seconds,'s'//achar(27)//'[0m'

start_time=real(dt_start_tot(7))+real(dt_start_tot(8))/1000.0+real(dt_start_tot(6))*ms+real(dt_start_tot(5))*sph
finish_time=real(dt_end_tot(7))+real(dt_end_tot(8))/1000.0+real(dt_end_tot(6))*ms+real(dt_end_tot(5))*sph
elapsed_time=finish_time-start_time
hours=elapsed_time/sph
minutes=mod(elapsed_time, sph)/ms
seconds=mod(minutes*ms, ms)
write(6,'(a,i4,a1,i3,a1,f6.2,a)') ''//achar(27)//'[38;2;10;156;253m wall-clock time :', int(hours),'h',int(minutes), &
    'm',seconds,'s'//achar(27)//'[0m'


write(6,*) ''//achar(27)//'[38;2;123;160;93msf_sed terminated'//achar(27)//'[0m'


end program sf_sed



