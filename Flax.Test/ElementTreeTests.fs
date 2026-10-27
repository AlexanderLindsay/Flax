module Tests.Flax.ElementTree

open Expecto

open Flax.Attributes.Configs
open Flax.Element
open Flax.ElementTreeModule

[<Tests>]
let elementTreeTests =
  testList "Element Tree" [
    testCase "empty tree" <| fun _ ->
      let tree = emptyTree

      Expect.isTrue tree.Connections.IsEmpty "Empty Tree Connections map should be empty"
      Expect.isTrue tree.Depth.IsEmpty "Empty Tree Depth map should be empty"
      Expect.isTrue tree.IdsLookup.IsEmpty "Empty Tree IdsLookup map should be empty"
      Expect.isTrue tree.Nodes.IsEmpty "Empty Tree Nodes map should be empty"
      Expect.isTrue tree.Parents.IsEmpty "Empty Tree Parents map should be empty"
      Expect.equal tree.Root { SequenceNumber = 0; Name = None } "Empty Tree Root id should be zeroed out"
    testCase "add element" <| fun _ ->
      let containerConfig = emptyContainerConfig
      let elementName = "TestElement"
      let element = {
        ElementId = { SequenceNumber = 1; Name = Some elementName }
        Dimensions = emptyDimensions
        ElementType = Container containerConfig
      }
      let tree = 
        emptyTree
        |> addElement element 0
      
      tree.Nodes
      |> Map.tryFind element.ElementId
      |> Expect.isSome
      <| "Element is added to nodes"

      tree.IdsLookup
      |> Map.tryFind elementName
      |> Expect.isSome
      <| "Named Element is added to Id Lookup"
  ]
