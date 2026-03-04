module mini_caml_fsharp_core.ResourceUtility

open System.IO
open System.Reflection

module ResourceUtility =
    let read_resource_as_text res_name =
        let res_name = $"mini_caml_fsharp_core.Resources.{res_name}"
        let assembly = Assembly.GetExecutingAssembly()
        use stream = assembly.GetManifestResourceStream(res_name)
        use reader = new StreamReader(stream)
        reader.ReadToEnd()