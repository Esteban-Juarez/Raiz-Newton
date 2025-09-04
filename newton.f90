program newton

implicit none

integer  :: icount       ! Variable contadora
integer  :: imax         ! Indica el numero maximo de repeticiones
real     :: x0           ! Punto inicial
real     :: eps          ! Tolerancia

! Datos de entrada
open(100, file="input_data.inp")
        read(100,*)
        read(100,*)x0, eps, imax
close(100)

! Se inicia el contador en cero
icount = 0

! Encabezado
write(*,20) "Contador", "Raiz"
write(*,21) icount, x0

! Inicializacion del ciclo
do while(icount < imax)
        x0 = x0 - f(x0)/df(x0)          ! Regla iterativa de Newton-Raphson
        icount = icount + 1

        if(abs(f(x0)) < eps)then
                write(*,21) icount, x0
                stop
        else
                write(*,21) icount, x0
        end if
end do

write(*,*) "Iteraciones excedidas"

20 format(2A15)
21 format(1I15, 1F15.8)

! Subprogramas

contains
        ! Funcion
        function f(x)
              implicit none
              real :: x         ! Variable independiente
              real :: f         ! Variable dependiente
              f = x**2 - 5.0
        end function f

        ! Derivada de la funcion
        function df(x)  
                implicit none
                real :: x       ! Variable independiente
                real :: df      ! Derivada
                df = 2.0 * x
        end function df
                
end program newton
