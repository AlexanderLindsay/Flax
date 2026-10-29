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

///builds a tree like
/// root
/// |- container
///   |- childOne
///   |- childTwo
///   |- childThree
///   |- nestedContainer
///     |- nestedChildOne
///     |- nestedChildTwo
/// |- topLevel
let setupTree () =
  let root = buildElement "root" 0 emptyContainerConfig
  let container = buildElement "container" 1 emptyContainerConfig
  let childOne = buildElement "childOne" 2 emptyContainerConfig
  let childTwo = buildElement "childTwo" 3 emptyContainerConfig
  let childThree = buildElement "childThree" 4 emptyContainerConfig
  let nestedContainer = buildElement "nestedContainer" 5 emptyContainerConfig
  let nestedChildOne = buildElement "nestedChildOne" 6 emptyContainerConfig
  let nestedChildTwo = buildElement "nestedChildTwo" 7 emptyContainerConfig
  let topLevel = buildElement "topLevel" 8 emptyContainerConfig

  let tree = 
    createTree root
    |> addChildElement root.ElementId container
    |> addChildElement container.ElementId childOne
    |> addChildElement container.ElementId childTwo
    |> addChildElement container.ElementId childThree
    |> addChildElement container.ElementId nestedContainer
    |> addChildElement nestedContainer.ElementId nestedChildOne
    |> addChildElement nestedContainer.ElementId nestedChildTwo
    |> addChildElement root.ElementId topLevel
  tree,[root.ElementId;container.ElementId;childOne.ElementId;childTwo.ElementId;childThree.ElementId;nestedContainer.ElementId;nestedChildOne.ElementId;nestedChildTwo.ElementId;topLevel.ElementId]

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

      let depth =
        tree.Depth
        |> Map.tryFind element.ElementId
      
      Expect.equal depth (Some 0) "root depth"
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
    testCase "addChildElement" <| fun _ ->
      let root = buildElement "root" 1 emptyContainerConfig
      let child = buildElement "child" 2 emptyContainerConfig

      let tree =
        createTree root
        |> addChildElement root.ElementId child
      
      let parent = 
        tree.Parents
        |> Map.tryFind child.ElementId
      
      Expect.equal parent (Some root.ElementId) "adds parent for child"

      let children =
        tree.Connections
        |> Map.tryFind root.ElementId
      
      Expect.equal children (Some [child.ElementId]) "adds connection"

      let depth =
        tree.Depth
        |> Map.tryFind child.ElementId
      
      Expect.equal depth (Some 1) "child depth"
    testCase "lookupElementId - root" <| fun _ ->
      let tree, ids = setupTree ()

      let actual = lookupElementId tree "root"
      let expected = Some ids.[0]

      Expect.equal actual expected "get root id"
    testCase "lookupElementId - container" <| fun _ ->
      let tree, ids = setupTree ()

      let actual = lookupElementId tree "container"
      let expected = Some ids.[1]

      Expect.equal actual expected "get container id"
    testCase "lookupElementId - nestedContainer" <| fun _ ->
      let tree, ids = setupTree ()

      let actual = lookupElementId tree "nestedContainer"
      let expected = Some ids.[5]

      Expect.equal actual expected "get nested container id"
    testCase "getChildren - root" <| fun _ ->
      let tree, ids = setupTree ()

      let actual = getChildElementIds ids.[0] tree
      let expected = [ids.[1];ids.[8]]

      Expect.containsAll actual expected "root children"
      Expect.hasLength actual 2 "only expected"
    testCase "getChildren - container" <| fun _ ->
      let tree, ids = setupTree ()

      let actual = getChildElementIds ids.[1] tree
      let expected = [ids.[2];ids.[3];ids.[4];ids.[5]]

      Expect.containsAll actual expected "container children"
      Expect.hasLength actual 4 "only expected"
    testCase "getChildren - nestedContainer" <| fun _ ->
      let tree, ids = setupTree ()

      let actual = getChildElementIds ids.[5] tree
      let expected = [ids.[6];ids.[7]]

      Expect.containsAll actual expected "nested container children"
      Expect.hasLength actual 2 "only expected"
    testCase "getChildren - childOne" <| fun _ ->
      let tree, ids = setupTree ()

      let actual = getChildElementIds ids.[2] tree
      let expected = []

      Expect.equal actual expected "childOne - no children"
    testCase "checkDepths" <| fun _ ->
      let tree, ids = setupTree ()

      let rootDepth = getDepth tree ids.[0]
      Expect.equal rootDepth 0 "root depth"

      let containerDepth = getDepth tree ids.[1]
      Expect.equal containerDepth 1 "container depth"

      let childOneDepth = getDepth tree ids.[2]
      Expect.equal childOneDepth 2 "childOne depth"

      let nestedContainerDepth = getDepth tree ids.[5]
      Expect.equal nestedContainerDepth 2 "nestedContainer depth"

      let nestedChildOneDepth = getDepth tree ids.[6]
      Expect.equal nestedChildOneDepth 3 "nestedChildOne depth"

      let topLevelDepth = getDepth tree ids.[8]
      Expect.equal topLevelDepth 1 "topLevel depth"
    testCase "getElement - root" <| fun _ ->
      let tree, ids = setupTree ()

      let element = getElement tree ids.[0]

      let elementId =
        element
        |> Option.map (fun e -> e.ElementId)

      Expect.equal elementId (Some ids.[0]) "get root element"
    testCase "getElement - nestedChildOne" <| fun _ ->
      let tree, ids = setupTree ()

      let element = getElement tree ids.[6]

      let elementId =
        element
        |> Option.map (fun e -> e.ElementId)

      Expect.equal elementId (Some ids.[6]) "get root element"
    testCase "getParent - root" <| fun _ ->
      let tree, ids = setupTree ()

      let actual = getParentId tree ids.[0]

      Expect.equal actual None "no parent for root"
    testCase "getParent - container" <| fun _ ->
      let tree, ids = setupTree ()

      let actual = getParentId tree ids.[1]

      Expect.equal actual (Some ids.[0]) "root is parent of container"
    testCase "getParent - nestedContainer" <| fun _ ->
      let tree, ids = setupTree ()

      let actual = getParentId tree ids.[5]

      Expect.equal actual (Some ids.[1]) "container is parent of nestedContainer"
    testCase "updateElement" <| fun _ ->
      let tree, ids = setupTree ()
      
      let elementId = ids.[1]
      let tree' =
        updateElement elementId (fun _ e ->
          Expect.equal e.ElementId elementId "update correct element"
          {e with Dimensions.Height = 1f }
        ) tree
      
      let updatedElement =
        getElement tree' elementId
      
      let actual =
        updatedElement
        |> Option.map (fun e -> e.Dimensions.Height)
      
      Expect.equal actual (Some 1f) "element is updated"
  ]

[<Tests>]
let elementTreeTraversalTests =
  testList "Element Tree Traversal" [
    testCase "breadthFirst" <| fun _ ->
      let tree, ids = setupTree ()

      let searchIds = breadthFirstSearch tree

      let actual = List.ofSeq searchIds
      let expected =
        [
          ids.[0];
          ids.[8];
          ids.[1];
          ids.[5];
          ids.[4];
          ids.[3];
          ids.[2];
          ids.[7];
          ids.[6];
        ]
      
      Expect.equal actual expected "ids in order"
    testCase "depthFirst" <| fun _ ->
      let tree, ids = setupTree ()

      let searchIds = depthFirstSearch tree

      let actual = List.ofSeq searchIds
      let expected =
        [
          ids.[8];
          ids.[7];
          ids.[6];
          ids.[5];
          ids.[4];
          ids.[3];
          ids.[2];
          ids.[1];
          ids.[0];
        ]
      
      Expect.equal actual expected "ids in order"
    testCase "foldTree" <| fun _ ->
      let tree, ids = setupTree ()

      let expectedParameters = 
        [
          (ids.[0], ([], true));
          (ids.[1], ([ids.[0]], true));
          (ids.[2], ([ids.[1];ids.[0]], false));
          (ids.[3], ([ids.[1];ids.[0]], false));
          (ids.[4], ([ids.[1];ids.[0]],  false));
          (ids.[5], ([ids.[1];ids.[0]], true));
          (ids.[6], ([ids.[5];ids.[1];ids.[0]], false));
          (ids.[7], ([ids.[5];ids.[1];ids.[0]], false));
          (ids.[8], ([ids.[0]], false));
        ]
        |> Map.ofList

      let folder = (fun path state id hasChildren ->
        let expectedValues = 
          expectedParameters
          |> Map.tryFind id
        
        Expect.isSome expectedValues "should have expected values"

        let (expectedPath, expectedHasChildren) =
          expectedValues
          |> Option.defaultValue ([], false)
        
        Expect.equal path expectedPath "path"
        Expect.equal hasChildren expectedHasChildren "hasChildren"

        (id :: state), true
      )

      let actual = foldTree folder [] tree

      let expected = [
          ids.[2];
          ids.[3];
          ids.[4];
          ids.[6];
          ids.[7];
          ids.[5];
          ids.[1];
          ids.[8];
          ids.[0];
      ]

      Expect.equal actual expected "order of calls"
    testCase "foldTree - skip container" <| fun _ ->
      let tree, ids = setupTree ()

      let expectedParameters = 
        [
          (ids.[0], ([], true));
          (ids.[1], ([ids.[0]], true));
          (ids.[2], ([ids.[1];ids.[0]], false));
          (ids.[3], ([ids.[1];ids.[0]], false));
          (ids.[4], ([ids.[1];ids.[0]],  false));
          (ids.[5], ([ids.[1];ids.[0]], true));
          (ids.[6], ([ids.[5];ids.[1];ids.[0]], false));
          (ids.[7], ([ids.[5];ids.[1];ids.[0]], false));
          (ids.[8], ([ids.[0]], false));
        ]
        |> Map.ofList

      let folder = (fun path state id hasChildren ->
        let expectedValues = 
          expectedParameters
          |> Map.tryFind id
        
        Expect.isSome expectedValues "should have expected values"

        let (expectedPath, expectedHasChildren) =
          expectedValues
          |> Option.defaultValue ([], false)
        
        Expect.equal path expectedPath "path"
        Expect.equal hasChildren expectedHasChildren "hasChildren"

        let foldChildren = id <> ids.[1]

        (id :: state), foldChildren
      )

      let actual = foldTree folder [] tree

      let expected = [
          ids.[1];
          ids.[8];
          ids.[0];
      ]

      Expect.equal actual expected "order of calls"
  ]
