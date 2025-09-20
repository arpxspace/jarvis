open System
open System.Threading
open FSharp.Control
open System.Net.Http
open System.Net.NetworkInformation
open System.Text
open System.Text.Json
open Domain
open System.Diagnostics
open System.Collections.Generic
open System.IO
open System.Threading.Tasks
open Spectre
open Spectre.Console
open FSharp.Json
open Anthropic
open ModelContextProtocol.Client
open Microsoft.Extensions.AI

// Define types for API request and response
type ClaudeContentBlock = { Type: string; Text: string }

type ClaudeResponse =
    { Id: string
      Content: ClaudeContentBlock[]
      Model: string
      StopReason: string
      StopSequence: string option
      Usage:
          {| InputTokens: int
             OutputTokens: int |} }

type ClaudeRequest =
    { Model: string
      [<JsonField("max_tokens")>]
      MaxTokens: int
      Messages: ChatMessage[]
      System: string
      Stream: bool }

module UI =
    let display (state: State) =

        let printBold (text: string) = AnsiConsole.Markup($"[bold]{text}[/]")

        match state.Message with
        | You _ ->
            printBold ">>>"
            printf " "
        | _ -> ()

        state

let MAX_QDRANT_CALLS = 1

let await f = f |> Async.RunSynchronously

let withNewChat (msg: Domain.Message) (convo: Conversation) =
    match msg with
    | Quit -> convo
    | You msg -> [ yield! convo; You msg ]
    | Jarvis msg -> [ yield! convo; Jarvis msg ]

let ask llm state : ChatContent =
    let (payload, httpRequest) =
        match llm with
        | Ollama _ ->
            let model = "jarvis"
            let payload = LLM.createPayload state (Ollama model)
            let request = Ollama.httpRequest payload
            (payload, request)
        | Claude _ ->
            let model = "claude-sonnet-4-20250514"
            let payload = LLM.createPayload state (Claude model)
            let request = Claude.httpRequest payload
            (payload, request)

    let parseHandler =
        match llm with
        | Ollama _ -> Ollama.parse
        | Claude _ -> Claude.parse

    let jsonOptions = JsonSerializerOptions(PropertyNameCaseInsensitive = true)

    LLM.makeRequest httpRequest parseHandler payload
    |> (fun stream ->
        async {
            let startInfo = ProcessStartInfo()
            startInfo.FileName <- $"/Users/amirpanahi/Documents/projects/jarvis/prettified-output/main"
            startInfo.UseShellExecute <- false
            startInfo.RedirectStandardInput <- true

            use proc = Process.Start(startInfo)
            use stdin = proc.StandardInput

            let! res =
                stream
                |> AsyncSeq.foldAsync<ParseContext, Event>
                    (fun acc content ->
                        async {
                            // printfn "%A" acc
                            // printfn ""

                            match content with
                            | ReceivedResponse res ->
                                do! stdin.WriteAsync(content.Serialize None (Some res)) |> Async.AwaitTask
                                do! stdin.FlushAsync() |> Async.AwaitTask

                                return
                                    { acc with
                                        Response = ChatContent.Text(acc.Response.Serialize() + res) }
                            | RequiresTool tool ->
                                do! stdin.WriteAsync(content.Serialize (Some tool.name) None) |> Async.AwaitTask
                                do! stdin.FlushAsync() |> Async.AwaitTask

                                return { acc with Tool = Some tool, "" }
                            | ConstructingToolSchema partial ->
                                let toolName =
                                    fst acc.Tool |> Option.map (fun x -> x.name) |> Option.defaultValue "Unknown"

                                do! stdin.WriteAsync(content.Serialize (Some toolName) None) |> Async.AwaitTask
                                do! stdin.FlushAsync() |> Async.AwaitTask
                                let toolUpdated = fst acc.Tool, snd acc.Tool + partial

                                return { acc with Tool = toolUpdated }
                            | CallTool ->
                                let latestTextOutput =
                                    acc.Response
                                    |> function
                                        | Text t -> t
                                        | _ -> ""

                                let _tool, toolInputs = acc.Tool

                                match _tool with
                                | Some tool ->
                                    let toolClient =
                                        state.McpServerTools
                                        |> Array.collect (fun x -> x |> Array.filter (fun y -> y.Name = tool.name))
                                        |> Array.tryHead

                                    match toolClient with
                                    | Some x ->
                                        let toolInputsProcessed = if String.IsNullOrEmpty toolInputs then "{}" else toolInputs.Trim()
                                        let toolInputsDict =
                                            toolInputsProcessed
                                            |> JsonSerializer.Deserialize<Dictionary<string, obj>>

                                        // Try to correctly parse the tool input JSON
                                        let! outcome =
                                            async {
                                                try

                                                    let functionArgs = AIFunctionArguments(toolInputsDict)

                                                    let! result =
                                                        x.InvokeAsync(functionArgs).AsTask() |> Async.AwaitTask

                                                    // Extract just the text content safely
                                                    let outcome =
                                                        try
                                                            let output =
                                                                result
                                                                |> JsonSerializer.Serialize
                                                                |> JsonSerializer.Deserialize<ModelContextProtocol.Protocol.CallToolResult>

                                                            let contentText =
                                                                if output.Content.Count > 0 then
                                                                    let firstContent = output.Content.Item 0
                                                                    match firstContent.Type with
                                                                    | "text" ->
                                                                        match firstContent with
                                                                        | :? ModelContextProtocol.Protocol.TextContentBlock as textBlock ->
                                                                            textBlock.Text
                                                                        | _ ->
                                                                            result |> JsonSerializer.Serialize
                                                                    | _ ->
                                                                        result |> JsonSerializer.Serialize
                                                                else
                                                                    result |> JsonSerializer.Serialize

                                                            Some contentText
                                                        with ex ->
                                                            printfn "Error processing tool response: %s" ex.Message
                                                            Some (result |> JsonSerializer.Serialize)

                                                    return outcome
                                                with ex ->
                                                    // Handle schema parsing errors
                                                    printfn "Error parsing tool schema: %s" ex.Message
                                                    return None
                                            }

                                        let toolResponseUser =
                                            { ``type`` = "tool_result"
                                              tool_use_id = tool.id
                                              content = outcome }

                                        let printToolCall =
                                            Event.ReceivedResponse $"\n> [{tool.name}] called w/ ```{toolInputsProcessed}```"
                                        do!
                                            stdin.WriteAsync(
                                                printToolCall.Serialize
                                                    None
                                                    None
                                            )
                                            |> Async.AwaitTask
                                        do!
                                            stdin.WriteAsync(
                                                content.Serialize
                                                    (Some tool.name)
                                                    None
                                            )
                                            |> Async.AwaitTask

                                        do! stdin.FlushAsync() |> Async.AwaitTask

                                        return
                                            { acc with
                                                Tool = None, ""
                                                Response =
                                                    JarvisToolResponse.Create toolInputs latestTextOutput { tool with input = toolInputsDict }
                                                    |> (fun x -> Some x, Some toolResponseUser)
                                                    |> ChatContent.Tool }
                                    | None -> return acc
                                | None -> return acc
                        })
                    { Response = ChatContent.Text ""
                      Tool = None, "" }

            stdin.Close()
            proc.WaitForExit()
            return res.Response
        })
    |> await

let withNewestPrompt state = List.last state.Conversation

let rec chat (state: State) (llm: LLM) =
    match state.Message with
    | You prompt ->
        state |> UI.display |> ignore

        match prompt with
        | Implicit response ->
            let newState =
                { state with
                    Message = "" |> ChatContent.Text |> Explicit |> Jarvis
                    Conversation = withNewChat (You(Explicit response)) state.Conversation } //end

            chat newState llm
        | Explicit response ->
            let input = System.Console.ReadLine()

            let newState =
                match input with
                | "/exit"
                | "/quit" -> { state with Message = Quit }
                | "/end" ->
                    { state with
                        Message = "" |> ChatContent.Text |> Explicit |> Jarvis
                        Conversation = withNewChat (You(Explicit response)) state.Conversation } //end
                | str ->
                    //append text to accumulated message
                    let accumulatedMsg = $"{response.Serialize()}\n{str}"

                    { state with
                        Message = You(Explicit(ChatContent.Text accumulatedMsg)) }

            chat newState llm
    | Jarvis said ->
        state |> UI.display |> ignore

        //ask for jarvis input -> ollama rest api call
        let response = state |> ask llm

        // printfn "%A" state.Conversation

        chat
            (match response with
             | Text t ->
                 { state with
                     Conversation = withNewChat (t |> ChatContent.Text |> Explicit |> Jarvis) state.Conversation
                     Message = You(Explicit(ChatContent.Text "")) }
             | Tool(jarvis_tr, user_tr) ->

                 let newConvo =
                     state.Conversation
                     |> withNewChat (Jarvis(Implicit(ChatContent.Tool(jarvis_tr, user_tr)))) //tool invoked
                     |> withNewChat (You(Implicit(ChatContent.Tool(jarvis_tr, user_tr)))) //tool answer

                 { state with
                     Conversation = newConvo
                     Message = "" |> ChatContent.Text |> Explicit |> Jarvis }) //request jarvis again after tool use done to generate outcome
            llm
    | Quit -> ()

let main argv =
    task {
        let isInternetAvailable () =
            try
                use ping = new System.Net.NetworkInformation.Ping()
                let reply = ping.Send("8.8.8.8") // Ping Google DNS
                reply.Status = IPStatus.Success
            with _ ->
                false

        let! mcpServers =
            task {
                let! config = MCP.readConfig $"{Directory.GetCurrentDirectory()}/mcp-servers.json"

                match config with
                | Some serverList ->
                    let! mcpClients = MCP.createClients serverList
                    let! tools = MCP.listTools mcpClients
                    return Some tools
                | None -> return None

            }

        let initially =
            { Message = You(Explicit(ChatContent.Text ""))
              Conversation = List.Empty
              WithLogging = true
              McpServerTools =
                mcpServers
                |> Option.map (fun x -> x |> Array.map snd)
                |> Option.defaultValue [||] }

        match argv |> Array.toList with
        | dll :: rest ->
            match rest with
            | [ "tools" ] -> MCP.display mcpServers true
            | [ "-l"] ->
                let llm =
                    match isInternetAvailable () with
                    | true -> Claude ""
                    | false -> Ollama "" // Ollama can be used offline

                MCP.display mcpServers false
                chat {initially with WithLogging = true } llm
            | _ ->
                let llm =
                    match isInternetAvailable () with
                    | true -> Claude ""
                    | false -> Ollama "" // Ollama can be used offline

                MCP.display mcpServers false
                chat initially llm
        | _ -> ()

        return 0
    }

let argv = System.Environment.GetCommandLineArgs()
main argv |> Async.AwaitTask |> Async.RunSynchronously |> ignore
