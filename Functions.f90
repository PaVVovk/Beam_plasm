    module functions
        implicit none
    contains
            
    function epsilon_e(E_r) result(eps_e)
		use variables
		integer :: k
		real(dp), intent(in) :: E_r(0:M-1)
		real(dp) :: eps_e(0:M-1)
 		do k = 0, M-1 
		    if (-k_e*E_r(k) < 0) then
		        eps_e(k) = 1.0_dp
		    else 
		        eps_e(k) = 0.0_dp
		    end if
		end do     
	end function epsilon_e	     
    
    function epsilon_i(E_r) result(eps_i)
        use variables
        integer :: k
        real(dp), intent(in) :: E_r(0:M-1)
		real(dp) :: eps_i(0:M-1)
        do k = 0, M-1
            if (k_i*E_r(k) < 0) then
		        eps_i(k) = 1.0_dp
		    else 
		        eps_i(k) = 0.0_dp
		    end if
		end do 
	end function epsilon_i
	
	function Q(z) result(q_i)
		use variables
		real(dp), intent(in) :: z
		real(dp) :: q_i, R_e, l_f
		R_e = 0.00753_dp * E_b ** 1.661_dp
		l_f = 129.0_dp * (rho * z + rho_f * z_f) / R_e
		if (l_f >= 1.0_dp) then
			q_i = 0.0_dp
		else
			q_i = j_b * 1.0e5_dp * rho / (2 * E_ion) * (0.78_dp - 0.0005_dp * E_b)	&
			      * E_b / R_e * (1 + sin(l_f * pi))
		end if
	end function Q
	
    end module functions	
