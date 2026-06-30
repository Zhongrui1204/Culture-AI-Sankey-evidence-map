install.packages(c("networkD3", "dplyr", "htmlwidgets", "jsonlite"))
library(networkD3)
library(dplyr)
library(htmlwidgets)
library(jsonlite)
links <- data.frame(
  source = c(
    "US–Pakistan", "Pakistan", "Turkey", "China–Germany",
    "China/Japan/Switzerland/UK", "International sample",
    "Poland–Spain", "Indonesia", "China–Pakistan",
    "UK–Mexico", "Philippines",
    
    "Uncertainty avoidance", "Uncertainty avoidance",
    "Organizational culture", "Organizational culture",
    "Personal values",
    "Sociotechnical imaginaries", "Sociotechnical imaginaries",
    "Cross-cultural acceptability", "Cross-cultural acceptability",
    "Cross-national context",
    "AKHLAK values/cultural agents", "AKHLAK values/cultural agents",
    "Cross-cultural context + support", "Cross-cultural context + support",
    "Cross-cultural context + support",
    "Individualism–collectivism",
    "Local cultural-historical context", "Local cultural-historical context",
    "Local cultural-historical context"
  ),
  target = c(
    "Uncertainty avoidance", "Organizational culture", "Organizational culture",
    "Personal values", "Sociotechnical imaginaries",
    "Cross-cultural acceptability", "Cross-national context",
    "AKHLAK values/cultural agents", "Cross-cultural context + support",
    "Individualism–collectivism", "Local cultural-historical context",
    
    "Cognitive responses", "Affective responses",
    "Behavioural responses", "Behavioural responses",
    "Cognitive responses",
    "Cognitive responses", "Relational responses",
    "Cognitive responses", "Relational responses",
    "Relational responses",
    "Behavioural responses", "Relational responses",
    "Cognitive responses", "Affective responses", "Behavioural responses",
    "Cognitive responses",
    "Behavioural responses", "Affective responses", "Relational responses"
  ),
  value = c(
    rep(1, 11),
    .5, .5,
    1, 1,
    1,
    .5, .5,
    .5, .5,
    1,
    .5, .5,
    1/3, 1/3, 1/3,
    1,
    1/3, 1/3, 1/3
  )
)
links <- links %>%
  group_by(source, target) %>%
  summarise(value = sum(value), .groups = "drop") %>%
  mutate(linkgroup = "flow")
nodes <- data.frame(
  name = c(
    "US–Pakistan", "Pakistan", "Turkey", "China–Germany",
    "China/Japan/Switzerland/UK", "International sample",
    "Poland–Spain", "Indonesia", "China–Pakistan",
    "UK–Mexico", "Philippines",
    
    "Uncertainty avoidance", "Organizational culture", "Personal values",
    "Sociotechnical imaginaries", "Cross-cultural acceptability",
    "Cross-national context", "AKHLAK values/cultural agents",
    "Cross-cultural context + support", "Individualism–collectivism",
    "Local cultural-historical context",
    
    "Cognitive responses", "Affective responses",
    "Relational responses", "Behavioural responses"
  )
)
nodes$group <- nodes$name
links$IDsource <- match(links$source, nodes$name) - 1
links$IDtarget <- match(links$target, nodes$name) - 1
cols <- c(
  "US–Pakistan" = "#8DD3C7",
  "Pakistan" = "#FFFFB3",
  "Turkey" = "#BEBADA",
  "China–Germany" = "#FB8072",
  "China/Japan/Switzerland/UK" = "#80B1D3",
  "International sample" = "#8DD3C7",
  "Poland–Spain" = "#B3DE69",
  "Indonesia" = "#FCCDE5",
  "China–Pakistan" = "#BC80BD",
  "UK–Mexico" = "#CCEBC5",
  "Philippines" = "#FFED6F",
  
  "Uncertainty avoidance" = "#FFFFB3",
  "Organizational culture" = "#BEBADA",
  "Personal values" = "#FB8072",
  "Sociotechnical imaginaries" = "#80B1D3",
  "Cross-cultural acceptability" = "#FDB462",
  "Cross-national context" = "#B3DE69",
  "AKHLAK values/cultural agents" = "#FCCDE5",
  "Cross-cultural context + support" = "#FDB462",
  "Individualism–collectivism" = "#CAB2D6",
  "Local cultural-historical context" = "#BC80BD",
  
  "Cognitive responses" = "#CCEBC5",
  "Affective responses" = "#FFED6F",
  "Relational responses" = "#A6CEE3",
  "Behavioural responses" = "#1F78B4",
  
  "flow" = "#E3E3E3"
)
colourScale <- JS(
  paste0(
    "d3.scaleOrdinal().domain(",
    toJSON(names(cols), auto_unbox = TRUE),
    ").range(",
    toJSON(unname(cols), auto_unbox = TRUE),
    ")"
  )
)
p <- sankeyNetwork(
  Links = as.data.frame(links),
  Nodes = as.data.frame(nodes),
  Source = "IDsource",
  Target = "IDtarget",
  Value = "value",
  NodeID = "name",
  NodeGroup = "group",
  LinkGroup = "linkgroup",
  colourScale = colourScale,
  fontSize = 10,
  fontFamily = "Times New Roman",
  nodeWidth = 16,
  nodePadding = 5,
  width = 960,
  height = 560,
  sinksRight = TRUE,
  iterations = 32
)
p <- onRender(p, '
function(el, x) {

  var svg = d3.select(el).select("svg");
  var w = el.getBoundingClientRect().width;
  var topShift = 18;

d3.select(el).selectAll(".link")
  .attr("transform", "translate(0," + topShift + ")")
  .style("stroke", "#CFCFCF")
  .style("stroke-opacity", 0.55)
  .style("mix-blend-mode", "multiply");

  d3.select(el).selectAll(".node")
    .attr("transform", function() {
      var old = d3.select(this).attr("transform");
      return old + " translate(0," + topShift + ")";
    });

  d3.select(el).selectAll(".node rect")
    .style("stroke", "#555555")
    .style("stroke-width", "0.4px");

  d3.select(el).selectAll(".node text")
    .style("font-family", "Times New Roman")
    .style("font-size", "10px")
    .style("font-weight", "normal");

  svg.append("text")
    .attr("x", w * 0.08)
    .attr("y", 12)
    .attr("text-anchor", "start")
    .style("font-family", "Times New Roman")
    .style("font-size", "11px")
    .style("font-weight", "bold")
    .text("Empirical setting");

  svg.append("text")
    .attr("x", w * 0.50)
    .attr("y", 12)
    .attr("text-anchor", "middle")
    .style("font-family", "Times New Roman")
    .style("font-size", "11px")
    .style("font-weight", "bold")
    .text("Cultural construct");

  svg.append("text")
    .attr("x", w * 0.84)
    .attr("y", 12)
    .attr("text-anchor", "middle")
    .style("font-family", "Times New Roman")
    .style("font-size", "11px")
    .style("font-weight", "bold")
    .text("Employee response domain");
}
')
p

saveWidget(p, "Figure3_Sankey_evidence_map_final.html", selfcontained = TRUE)


