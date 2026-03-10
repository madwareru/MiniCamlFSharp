module mini_caml_fsharp_core.Document

open System.Text
open System.Globalization

type Pos = Pos of int * int

type TextElement = TextElement of char list

type Document(filename: string, lines: TextElement array array) =
    member this.FileName = filename

    member this.Lines = lines

    member this.Enumerate =
        seq {
            let mutable current_line = 1
            let mutable current_column = 1
            for line in this.Lines do
                for text_element in line do
                    yield (Pos(current_line, current_column), text_element)
                    current_column <- current_column + 1

                current_line <- current_line + 1
                current_column <- 1
        }

    member this.GenErrorMessage (span : Pos * Pos) (error_code : int) (message : string)=
        let Pos(start_line, start_column), Pos(end_line, end_column) = span
        let mutable builder = StringBuilder()
        builder <- builder.Append "\x1B[31m"
        builder <- builder.Append $"error[{error_code}]"
        builder <- builder.AppendLine "\x1B[0m"
        builder <- builder.AppendLine $" --> {this.FileName}:{start_line}:{start_column}"
        if this.Lines.Length = 0 then
            builder <- builder.AppendLine $" = {message}"
            builder.ToString()
        else
            let start_line' = max 1 (start_line - 2)
            let end_line' = min (end_line + 2) this.Lines.Length
            
            let mutable line_number_length = 0
            let mutable x = end_line'
            while x > 0 do
                line_number_length <- line_number_length + 1
                x <- x / 10
            
            for line_number in start_line'..end_line' do
                let line = this.Lines[line_number-1]
                let mutable column_number = 1
                let line_number_str = line_number.ToString()
                let spaces = line_number_length - line_number_str.Length
                for _ in 0..spaces do
                    builder <- builder.Append " "
                builder <- builder.Append $"%s{line_number_str} | "
                for TextElement chars in line do
                    if (line_number = start_line) && (column_number = start_column) then
                        builder <- builder.Append "\x1B[31m\x1B[7m"
                        
                    for c in chars do
                        builder <- builder.Append c
                        
                    if (line_number = end_line) && (column_number = end_column) then
                        builder <- builder.Append "\x1B[0m"
                    
                    column_number <- column_number + 1
                    
                if (line_number = end_line) && (column_number = end_column) then
                    // специальный случай где мы ругаемся на EOF, указывая на символ за пределом строки
                    builder <- builder.Append "\x1B[31m\x1B[7m"
                    builder <- builder.Append "!!!EOF!!!"
                    builder <- builder.Append "\x1B[0m"
                    
                builder <- builder.AppendLine()
            
            for _ in 0..line_number_length do
                builder <- builder.Append " "
            builder <- builder.AppendLine $" = {message}"
            
            builder.ToString()

    static member Make filename (text: string) =
        let iter_text_elements (line: string) =
            let text_elements = StringInfo.GetTextElementEnumerator(line)

            seq {
                while text_elements.MoveNext() do
                    let text_element = TextElement(text_elements.GetTextElement() |> Seq.toList)
                    yield text_element
            }

        Document(
            filename,
            text.Replace("\r\n", "\n").Normalize(NormalizationForm.FormC).Split('\n')
                |> Array.map (fun line -> line |> iter_text_elements |> Seq.toArray)
        )
