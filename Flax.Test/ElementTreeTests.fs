module Tests.Flax.ElementTree

open Expecto

open Flax.Attributes.Configs
open Flax.Element
open Flax.ElementTreeModule

let buildElement name num config =
    {
      ElementId = { SequenceNumber = num; Name = Some name }
      Dimensions = emptyDimensions
      ElementType = Container config
    }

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
    testCase "create tree with root" <| fun _ ->
      let containerConfig = emptyContainerConfig
      let elementName = "TestElement"
      let element = {
        ElementId = { SequenceNumber = 1; Name = Some elementName }
        Dimensions = emptyDimensions
        ElementType = Container containerConfig
      }
      let tree = 
        createTree element
      
      tree.Nodes
      |> Map.tryFind element.ElementId
      |> Expect.isSome
      <| "Element is added to nodes"

      tree.IdsLookup
      |> Map.tryFind elementName
      |> Expect.isSome
      <| "Named Element is added to Id Lookup"

      Expect.equal tree.Root element.ElementId "Root Id"
    testCase "add one connection" <| fun _ ->
      let elementParent = buildElement "parent" 1 emptyContainerConfig
      let elementChild = buildElement "child" 2 emptyContainerConfig

      let tree =
        emptyTree
        |> addElement elementParent 0
        |> addElement elementChild 1
        |> addConnection elementParent.ElementId elementChild.ElementId
      
      let parent = 
        tree.Parents
        |> Map.tryFind elementChild.ElementId
      
      Expect.equal parent (Some elementParent.ElementId) "adds parent"

      let children =
        tree.Connections
        |> Map.tryFind elementParent.ElementId
      
      Expect.equal children (Some [elementChild.ElementId]) "adds connection"
    testCase "add two connections" <| fun _ ->
      let elementParent = buildElement "parent" 1 emptyContainerConfig
      let elementChildOne = buildElement "child1" 2 emptyContainerConfig
      let elementChildTwo = buildElement "child2" 3 emptyContainerConfig

      let tree =
        emptyTree
        |> addElement elementParent 0
        |> addElement elementChildOne 1
        |> addElement elementChildTwo 1
        |> addConnection elementParent.ElementId elementChildOne.ElementId
        |> addConnection elementParent.ElementId elementChildTwo.ElementId
      
      let parentOne = 
        tree.Parents
        |> Map.tryFind elementChildOne.ElementId
      
      Expect.equal parentOne (Some elementParent.ElementId) "adds parent for child one"

      let parentTwo = 
        tree.Parents
        |> Map.tryFind elementChildOne.ElementId
      
      Expect.equal parentTwo (Some elementParent.ElementId) "adds parent for child two"

      let children =
        tree.Connections
        |> Map.tryFind elementParent.ElementId
      
      Expect.equal children (Some [elementChildTwo.ElementId;elementChildOne.ElementId]) "adds connection"
  ]
