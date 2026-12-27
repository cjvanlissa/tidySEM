skip_if_not_installed("dagitty")

# Nodes are plotted where dagitty::plot.dagitty() puts them, up to a scale
# factor; the y-axis of dagitty points down
expect_same_positions <- function(graph){
  nodes <- prepare_graph(graph)$nodes
  pos <- dagitty::coordinates(graph)
  expect_setequal(nodes$name, names(pos$x))
  distances <- function(x, y) as.vector(outer(x, x, "-") + 1i*outer(y, y, "-"))
  plotted <- distances(nodes$x, nodes$y)
  expected <- distances(pos$x[nodes$name], -pos$y[nodes$name])
  expect_equal(plotted / max(Mod(plotted)), expected / max(Mod(expected)))
}

test_that("Nodes of dagitty objects are plotted at their positions", {
  expect_same_positions(dagitty::dagitty('dag{
    x [pos="0,0"] m [pos="1,-1"] y [pos="2,0"] x -> m -> y x -> y
  }'))
  for(example in c("Kampen", "Shrier", "Thoemmes")){
    expect_same_positions(dagitty::getExample(example))
  }
})

test_that("Nodes of dagitty objects do not overlap", {
  nodes <- prepare_graph(dagitty::getExample("Kampen"))$nodes
  expect_equal(nrow(nodes), 12)
  gaps <- dist(nodes[c("x", "y")], method = "maximum")
  expect_gte(min(gaps), 1)
})

test_that("Positions of dagitty objects can be replaced by a layout", {
  graph <- dagitty::dagitty('dag{x [pos="0,0"] y [pos="1,1"] x -> y}')
  nodes <- prepare_graph(graph, layout = get_layout("y", "x", rows = 1))$nodes
  expect_equal(nodes$y[1], nodes$y[2])
  expect_lt(nodes$x[nodes$name == "y"], nodes$x[nodes$name == "x"])
})

test_that("Tags of dagitty nodes are detected", {
  nodes <- get_nodes(dagitty::dagitty("dag{x [exposure] z [adjusted] x <- z}"))
  expect_equal(nodes$adjusted, c(NA, TRUE))
})
