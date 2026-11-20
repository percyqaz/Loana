namespace Loana.Desktop.Quizzes

open System.Drawing
open Loana.Language

type GermanPracticeQuestion =

    static let GERMAN_BG = Color.FromArgb(0xFF_200000)
    static let ANSWER_BG = Color.FromArgb(0xFF_050505)

    static member Create(front: AnnotationTree, back: AnnotationTree) : Question =
        {
            Front = AnnotationTreeRenderer.to_question_side(front, GERMAN_BG)
            Back = AnnotationTreeRenderer.to_question_side(back, ANSWER_BG)
            Answer = AnnotationTree.flatten_tree back
        }

[<CustomEquality; NoComparison>]
type Quiz =
    {
        Name: string
        Key: string
        Questions: unit -> Question array
    }

    override this.Equals(obj: obj) : bool =
        match obj with
        | :? Quiz as q -> q.Name = this.Name
        | _ -> false

    override this.GetHashCode() : int = this.Name.GetHashCode()
