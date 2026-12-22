package h8io.cfg

// The compiler keeps these aliases in a class named after this file, Aliases$package, and the programs compiled against
// them name it: renaming the file, or moving an alias to another, breaks them.

/** Type alias for [[INode]] with an unspecified path type, used throughout the API when the concrete [[Id]] subtype
  * does not matter.
  */
type Node = INode[Id]
