document.getElementById("ss_include").addEventListener('click', function(e){
		e.target.closest('button').classList.toggle('pressed');
		document.getElementById("r_ss_include").classList.toggle('pressed');})

	document.getElementById("ss_orders").addEventListener('click', function(e){
		e.target.closest('button').classList.toggle('pressed');
		document.getElementById("r_ss_orders").classList.toggle('pressed');})

	document.getElementById("dh_include").addEventListener('click', function(e){
		e.target.closest('button').classList.toggle('pressed');
		document.getElementById("r_dh_include").classList.toggle('pressed');})

	document.getElementById("dh_div").addEventListener('click', function(e){
		e.target.closest('button').classList.toggle('pressed');
		document.getElementById("r_dh_div").classList.toggle('pressed');})

	document.getElementById("dh_mass").addEventListener('click', function(e){
		e.target.closest('button').classList.toggle('pressed');
		document.getElementById("r_dh_mass").classList.toggle('pressed');})

	document.getElementById("dt_days").addEventListener('click', function(e){
		e.target.closest('button').classList.toggle('pressed');
		document.getElementById("r_dt_days").classList.toggle('pressed');})

	document.getElementById("dt_div").addEventListener('click', function(e){
		e.target.closest('button').classList.toggle('pressed');
		document.getElementById("r_dt_div1").classList.toggle('pressed');
		//document.getElementById("r_dt_div2").classList.toggle('pressed');
		})

	document.getElementById("dt_mass").addEventListener('click', function(e){
		e.target.closest('button').classList.toggle('pressed');
		document.getElementById("r_dt_mass1").classList.toggle('pressed');
		//document.getElementById("r_dt_mass2").classList.toggle('pressed');
		})


	document.getElementById("dt_habitats").addEventListener('click', function(e){
		e.target.closest('button').classList.toggle('pressed');
		document.getElementById("r_dt_habitats1").classList.toggle('pressed');
		document.getElementById("r_dt_habitats2").classList.toggle('pressed');
		//document.getElementById("r_dt_habitats3").classList.toggle('pressed');
		//document.getElementById("r_dt_habitats4").classList.toggle('pressed');
		})