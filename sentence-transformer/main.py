# server.py (Python FastAPI server)
import uvicorn
from fastapi import FastAPI
import json
from sentence_transformers import SentenceTransformer
from typing import Any

app = FastAPI()

model = SentenceTransformer(
    "Qwen/Qwen3-Embedding-0.6B",
    model_kwargs={"device_map": "auto"},
)

@app.post("/encode")
async def encode(request: dict[str,Any]) -> Any:
    raw_embedding = model.encode_query(request["query"])
    embedding = raw_embedding.tolist()
    return json.dumps({"embedding": embedding, "lenght": len(embedding)})

if __name__ == "__main__":
    uvicorn.run(app, port=8001)
