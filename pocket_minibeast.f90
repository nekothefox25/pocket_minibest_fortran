program pocket_minibeast
	implicit none
	type :: Move
		character*10 :: name 
		integer :: power
		integer :: accuracy
		integer :: pp
	end type
	
	type :: Minibeast
		character*10 :: name
		integer :: hp
		integer :: level
		integer :: speed
		type(Move), dimension(2) :: moves
	end type

	type :: fighters
		type(Minibeast) :: a
		type(Minibeast) :: b
	end type


	type(Move) :: tackle = Move(name="tackle", power=15, accuracy=100, pp=35)
	type(Move) :: spit = Move(name="spit", power=100, accuracy=30, pp=5)
	type(Move) :: slap = Move(name="slap", power=20, accuracy=100, pp=25)

	type(Minibeast) :: frog
	type(Minibeast) :: beetle	

	integer :: Q = 0
	type(Minibeast) :: battle_frog, battle_beetle

	frog%name = "frog"
	frog%hp = 80
	frog%level = 5
	frog%speed = 9


	beetle%name = "beetle"
	beetle%hp = 80
	beetle%level = 5
	beetle%speed = 10

	frog%moves(1) = tackle
	frog%moves(2) = spit
	beetle%moves(1) = tackle
	beetle%moves(2) = slap
	
	print *, "enter number of battles to take place: "
	read *, Q
	
	do while(Q > 0)
		print *, Q
		battle_frog = frog
		battle_beetle = beetle	
		call battle(battle_frog, battle_beetle)
		Q = Q - 1
	end do
	

	contains
	
	function rnd(first, last) result(number)
		integer :: first, last, number
		real :: rand_val
		call random_number(rand_val)
		number = first + floor((last + 1 - first) * rand_val)
	end function rnd

	function attack(attacker, target, move) result(a_result)
		type(Minibeast) :: attacker
		type(Minibeast) :: target
		type(fighters) :: a_result
		integer :: move
		print *, attacker%name, " used ", attacker%moves(move)%name
		if (rnd(0, 100) <= attacker%moves(move)%accuracy) then
			if (attacker%moves(move)%pp > 0) then
				target%hp = target%hp - attacker%moves(move)%power
				print *, attacker%moves(move)%name, "hit!"
			else
				print *, "but there was no pp left, it struggled!"
				attacker%hp = attacker%hp - 10
				target%hp = target%hp - 5

			end if
		else
			print *, "attack missed!"
		end if
		attacker%moves(move)%pp = attacker%moves(move)%pp - 1
		a_result = fighters(a=attacker, b=target)
	end function attack
	
	subroutine battle(a, b)
		type(Minibeast) :: a
		type(Minibeast) :: b
		integer :: aNextMove
		integer :: bNextMove
		type(fighters) :: Minibeasts

		do while (a%hp > 0 .and. b%hp > 0)
			print *, a%name, "hp: ", a%hp
			print *, b%name, "hp: ", b%hp
			aNextMove = rnd(1, size(a%moves))
			bNextMove = rnd(1, size(b%moves))

			if (a%speed < b%speed) then
				Minibeasts = attack(b, a, bNextMove)
				b = Minibeasts%a
				a = Minibeasts%b
	
				if (a%hp <= 0) then
					print *, a%name, " fainted"
					exit
				end if			
	
				Minibeasts = attack(a, b, aNextMove)
                                b = Minibeasts%b
                                a = Minibeasts%a

				if (b%hp <= 0) then
					print *, b%name, " fainted"
					exit
				end if
			else
				Minibeasts = attack(a, b, aNextMove)
				a = Minibeasts%a
				b = Minibeasts%b

				if (b%hp <= 0) then
                                        print *, b%name, " fainted"
					exit
                                end if

				Minibeasts = attack(b, a, bNextMove)
                                b = Minibeasts%a
                                a = Minibeasts%b

				if (a%hp <= 0) then
                                        print *, a%name, " fainted"
					exit
                                end if			

			end if

		end do
		
	end subroutine battle
		
end program pocket_minibeast
