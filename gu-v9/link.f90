


cnt_outlet=0

allocate(outlet_id(n_el))   ! numero massimo di outlet pari al numero degli elementi della thalweg network

do cnt_el=1,n_el   ! contatore su tutti gli elementi della thalweg network
    n_pt_el=tw_net(cnt_el)%npt  ! numero punti del ramo della thlweg network
    allocate(tw_net(cnt_el)%id_pt(n_pt_el))  ! Forse non serve nemmeno memorizzarli tutti
    id_curr=tw_net(cnt_el)%id_start
    allocate(tw_net(cnt_el)%pos_jun_el_ord(tw_net(cnt_el)%n_jun))
    cnt_ord_jun=0
    do cnt_pt=1,n_pt_el
       tw_net(cnt_el)%id_pt(cnt_pt)=id_curr
       do cnt_jun=1,tw_net(cnt_el)%n_jun
          id_jun=tw_net( tw_net(cnt_el)%id_jun(cnt_jun) )%id_end
          if (id_curr == id_jun) then
             cnt_ord_jun=cnt_ord_ju+1
             tw_net(cnt_el)%pos_jun_el_ord(cnt_ord_jun)=cnt_pt
          end if
          id_curr=tw_pt(id_curr)%fldir
       end do
    end do    
end do

cnt_link=0
do cnt_el=1,cnt_outlet
   
   cnt_fifo=1
   pos_fifo=1
   allocate(fifo(n_el))  ! dimensione massima solo nel caso in cui ci sia un solo outlet nel bacino      
   fifo(cnt_fifo)=cnt_el   
   do while (cnt_fifo >= pos_fifo)
       curr_el=fifo(pos_fifo)
       pos_jun=tw_net(curr_el)%n_jun  ! numero di junction, l'ultima è quella che si incotra prima partendo dal basso

       npt_link=tw_net(curr_el)%pos_jun_el_ord(pos_jun)-tw_net(curr_el)%npt
       
       cnt_link=cnt_link+1
       link(cnt_link)%npt=npt_link
       allocate(link(cnt_link)%id_pt(npt_link))
       link(cnt_link)%id_pt=tw_net(curr_el)%id_pt(pos_jun:tw_net(curr_el)%npt)
       
       cnt_fifo=cnt_fifo+1
       fifo(cnt_fifo)=curr_el ! id della parte rimanente dell'elemento tagliato
       cnt_fifo=cnt_fifo+1
       fifo(cnt_fifo)=tw_net(curr_el)%id_jun(pos_jun)

!Il problema è che così se ho più link che convergono mel medesimo nodo?

       pos_fifo=pos_fifo+1
   end do



end do