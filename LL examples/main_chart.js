
movingAvg = function (data, n) {
  var results = [];
var N =data.length;
for (var i = 1; i < N-1; i++)
{
    var mean = (data[i][1] + data[i-1][1] + data[i+1][1])/3.0;
    results.push([i,mean]);
}
return results;
}



var margin = {top: 10, right: 30, bottom: 60, left: 60},
    width = 500 - margin.left - margin.right,
    height = 500 - margin.top - margin.bottom;

var svg = d3.select("#main_chart")
  .append("svg")
  .attr("width", '100%')
  .attr("id", "mainchart")
    .attr("height", '100%')
    .attr('viewBox','0 0 '+(Math.min(width,height)+ margin.top + margin.bottom)+' '+(Math.min(width,height)+ margin.top + margin.bottom))
    .attr('preserveAspectRatio','meet')
    .append("g")
    .attr("transform", "translate(30,10)");

//Read the data
d3.csv("https://raw.githubusercontent.com/AriGrele/AriGrele.github.io/refs/heads/master/LL%20examples/assets/example_dataset.csv",

  

  // When reading the csv, I must format variables:
  function(d){
    return { date : d3.timeParse("%Y-%m-%d %H:%M:%S")(d.date), name : d.name, value:d.value, order:d.order}
  },
	

  // Now I can use this dataset:
  function(data) {
	var allGroup1 = d3.map(data, function(d){return d.order;}).keys()

    // add the options to the button
    d3.select("#selectButton")
      .selectAll('myOptions')
     	.data(allGroup1)
      .enter()
    	.append('option')
      .text(function (d) { return d; }) // text showed in the menu
      .attr("value", function (d) { return d; }) // corresponding value returned by the button

	var allGroup = ["abnd", "rich", "shan"]

var dataFilter = data.filter(function(d){return d.order=="All insects"})

    // group the data: I want to draw one line per group
  var sumstat = d3.nest() // nest function allows to group the calculation per level of a factor
    .key(function(d) { return d.name;})
    .entries(dataFilter)
	

// color palette
  var res = sumstat.map(function(d){ return d.key }) // list of group names
  var color = d3.scaleOrdinal()
    .domain(res)
    .range(["#181C43","#B23727","#A8C1CB"])


    // Add X axis --> it is a date format
    var x = d3.scaleTime()
      .domain(d3.extent(data, function(d) { return d.date; }))
      .range([ 0, width ]);
    xAxis = svg.append("g")
      .attr("transform", "translate(0," + height + ")")
      .call(d3.axisBottom(x));

    // Add Y axis
    var y = d3.scaleLinear()
      .domain([-0.1, 0.1+d3.max(data, function(d) { return +d.value; })])
      .range([ height, 0 ]);
    yAxis = svg.append("g")
      .call(d3.axisLeft(y));

    // Add a clipPath: everything out of this area won't be drawn.
    var clip = svg.append("defs").append("svg:clipPath")
        .attr("id", "clip")
        .append("svg:rect")
        .attr("width", width )
        .attr("height", height )
        .attr("x", 0)
        .attr("y", 0);

    // Add brushing
    var brush = d3.brushX()                   // Add the brush feature using the d3.brush function
        .extent( [ [0,0], [width,height] ] )  // initialise the brush area: start at 0,0 and finishes at width,height: it means I select the whole graph area
        .on("end", function(){updateChart(d3.select("#selectButton").property("value"))})               // Each time the brush selection changes, trigger the 'updateChart' function



// Add dots
   var scatter = svg.append('g')
    .attr("clip-path", "url(#clip)")

  // Add circles
  scatter
    .selectAll("Circles")
    .data(dataFilter)
    .enter()
    .append("circle")
      .attr("class", "scatter") 
      .attr("cx", function (d) { return x(d.date); } )
      .attr("cy", function (d) { return y(d.value); } )
      .attr("r", 2) 
      .style("opacity", .15)
	.style("fill", function(d){ return color(d.name) })

    // Create the line variable: where both the line and the brush take place

 // Add the line
	roll_n = Math.ceil(((x.domain()[1]-x.domain()[0])/1000.0/3600.0)/5.0);


    var line = svg.append('g')
      .attr("clip-path", "url(#clip)")

svg.selectAll(".line")
	.data(sumstat)
      .enter()
      .append("path")

      .attr("class", "line") 
    .attr("clip-path", "url(#clip)")
        .attr("fill", "none")
        .attr("stroke", function(d){ return color(d.key) })
        .attr("stroke-width", 4.5)
        .attr("d", function(d){

return d3.line()
	.curve(curveNMoveAge.N(roll_n))
        .x(function(d) { return x(d.date) })
        .y(function(d) { return y(d.value) })
(d.values)}
        )

    // Add the brushing
    line
      .append("g")
        .attr("class", "brush")
        .call(brush);

    // A function that set idleTimeOut to null
    var idleTimeout
    function idled() { idleTimeout = null; }







    function updateChart(selectedGroup){
	console.log(selectedGroup );

	dataFilter = data.filter(function(d){return d.order==selectedGroup})

    // group the data: I want to draw one line per group
  sumstat = d3.nest() // nest function allows to group the calculation per level of a factor
    .key(function(d) { return d.name;})
    .entries(dataFilter)

      // What are the selected boundaries?
      extent = d3.event.selection
      if(extent){
x.domain([ x.invert(extent[0]), x.invert(extent[1]) ])

y.domain([-0.1, 0.1+d3.max(dataFilter, function(d) { if(d.date>x.domain()[0] & d.date<x.domain()[1]){return +d.value;}else{return 0;} })])

svg.selectAll(".brush").call(brush.move, null) 
        
      }else{
y.domain([-0.1, 0.1+d3.max(dataFilter, function(d) { if(d.date>x.domain()[0] & d.date<x.domain()[1]){return +d.value;}else{return 0;} })])
}

      // Update axis and line position
      xAxis.transition().duration(1000).call(d3.axisBottom(x))
      yAxis.transition().duration(1000).call(d3.axisLeft(y))

	
	roll_n = Math.ceil(((x.domain()[1]-x.domain()[0])/1000.0/3600.0)/5.0);


// Add dots

    //line = svg.append('g')
     // .attr("clip-path", "url(#clip)")

line = svg.selectAll(".line")
	.data(sumstat)
      .enter()
      .append("path")

      .attr("class", "line") 
    .attr("clip-path", "url(#clip)")
        .attr("fill", "none")
        .attr("stroke", function(d){ return color(d.key) })
        .attr("stroke-width", 4.5)
        .attr("d", function(d){

return d3.line()
	.curve(curveNMoveAge.N(roll_n))
        .x(function(d) { return x(d.date) })
        .y(function(d) { return y(d.value) })
(d.values)}
        )

//line
 //     .append("g")
  //      .attr("class", "brush")
   //     .call(brush);


      svg.selectAll(".line")
          .transition()
          .duration(1000)
          .attr("d", function(d){
	return d3.line()
	.curve(curveNMoveAge.N(roll_n))
        .x(function(d) { return x(d.date) })
        .y(function(d) { return y(d.value) })
	(d.values)}
        )


scatter
      .selectAll("circle")
      .data(dataFilter)
      .transition().duration(1000)
      .attr("cx", function (d) { return x(d.date); } )
      .attr("cy", function (d) { return y(d.value); } )

var timedisp = " day";
var timen = roll_n*15/60/24;
if(timen<1){
	timedisp = " hour"
	timen = roll_n*15/60;}
if(timen<1){
	timedisp = " minute"
	timen = roll_n*15;}

document.getElementById("daterange").textContent=x.domain()[0].toLocaleDateString("en-US")+" to "+x.domain()[1].toLocaleDateString("en-US")
document.getElementById("caption").textContent="Average observations per image with " + Math.round(timen*10)/10.0+timedisp+ " rolling average" ;

}

    // If user double click, reinitialize the chart
    svg.on("dblclick",function(){
      x.domain(d3.extent(dataFilter, function(d) { return d.date; }))
	y.domain([-0.1, 1+d3.max(dataFilter, function(d) { if(d.date>x.domain()[0] & d.date<x.domain()[1]){return +d.value;}else{return 0;} })])

      xAxis.transition().call(d3.axisBottom(x))
      yAxis.transition().call(d3.axisLeft(y))

roll_n = Math.ceil(((x.domain()[1]-x.domain()[0])/1000.0/3600.0)/5.0);
      svg.selectAll(".line")
        .transition()
        .attr("d", function(d){
return d3.line()
	.curve(curveNMoveAge.N(roll_n))
        .x(function(d) { return x(d.date) })
        .y(function(d) { return y(+d.value) })
(d.values)}
        )
scatter
      .selectAll("circle")
      .transition()
      .attr("cx", function (d) { return x(d.date); } )
      .attr("cy", function (d) { return y(d.value); } )

var timedisp = " day";
var timen = roll_n*15/60/24;
if(timen<1){
	timedisp = " hour"
	timen = roll_n*15/60;}
if(timen<1){
	timedisp = " minute"
	timen = roll_n*15;}

document.getElementById("daterange").textContent=x.domain()[0].toLocaleDateString("en-US")+" to "+x.domain()[1].toLocaleDateString("en-US")
document.getElementById("caption").textContent="Average observations per image with " + Math.round(timen*10)/10.0+timedisp+ " rolling average" ;

    });

d3.select("#selectButton").on("change", function(d){updateChart(d3.select(this).property("value"))})

var timedisp = " day";
var timen = roll_n*15/60/24;
if(timen<1){
	timedisp = " hour"
	timen = roll_n*15/60;}
if(timen<1){
	timedisp = " minute"
	timen = roll_n*15;}

document.getElementById("daterange").textContent=x.domain()[0].toLocaleDateString("en-US")+" to "+x.domain()[1].toLocaleDateString("en-US")
document.getElementById("caption").textContent="Average observations per image with " + Math.round(timen*10)/10.0+timedisp+ " rolling average" ;



})
