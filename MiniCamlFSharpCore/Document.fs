module mini_caml_fsharp_core.Document

open System.Text
open System.Globalization

type Pos = Pos of int * int

type TextElement = TextElement of char list

type Document =
    { filename: string
      lines: TextElement array array }

module Document =
    let make filename (text: string) =
        let iter_text_elements (line: string) =
            let text_elements = StringInfo.GetTextElementEnumerator(line)

            seq {
                while text_elements.MoveNext() do
                    let text_element = TextElement(text_elements.GetTextElement() |> Seq.toList)
                    yield text_element
            }

        { filename = filename
          lines =
            text.Replace("\r\n", "\n").Normalize(NormalizationForm.FormC).Split('\n')
            |> Array.map (fun line -> line |> iter_text_elements |> Seq.toArray) }

    let enumerate (document: Document) =
        seq {
            let mutable current_line = 1
            let mutable current_column = 1
            for line in document.lines do
                for text_element in line do
                    yield (Pos(current_line, current_column), text_element)
                    current_column <- current_column + 1

                current_line <- current_line + 1
                current_column <- 1
        }
