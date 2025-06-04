final output of computation expression should be a flat list of elements in the order they should be rendered
so that means a builder that opens an element context, builds nested elements, then adds the element to the final list
this ends up being similar but not the same to the bolero approach

https://github.com/fsbolero/Bolero/issues/249
https://gist.github.com/Tarmil/afcf5f50e45e90200eb7b01615b0ffc0
https://github.com/nicbarker/clay/tree/main?tab=readme-ov-file
https://github.com/dotnet/aspnetcore/blob/main/src/Components/Components/src/Rendering/RenderTreeBuilder.cs
https://stackoverflow.com/questions/66702741/f-saying-value-not-defined-in-computation-expression/66710942#66710942
https://stackoverflow.com/questions/39965684/how-to-define-custom-operator-in-computational-expression
https://gist.github.com/fsoikin/ed822e66fc12bcfcf83b3fdcdcfd1882
https://stackoverflow.com/questions/73225646/f-nested-computation-expression-with-custom-operator