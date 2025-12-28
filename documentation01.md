# BLUPF90 AI Agent - Complete Implementation Guide

## Table of Contents
1. [Introduction](#introduction)
2. [Understanding BLUPF90](#understanding-blupf90)
3. [Project Setup](#project-setup)
4. [Core Implementation](#core-implementation)
5. [Web Application](#web-application)
6. [Usage Examples](#usage-examples)
7. [Deployment](#deployment)

## Introduction

This guide provides a complete implementation for creating an AI agent that generates parameter files for BLUPF90 programs, specifically for `renumf90`. The system uses natural language processing to understand user requests and outputs properly formatted parameter files.

## Understanding BLUPF90

### What is BLUPF90?
BLUPF90 is a suite of programs for genetic evaluation using BLUP (Best Linear Unbiased Prediction). The typical workflow involves:

1. **renumf90** - Creates parameter files and renumbers data
2. **airemlf90** or **gibbsf90** - Runs the actual analysis

### Key Components of a renumf90 Parameter File

```fortran
DATAFILE
data.txt
NUMBER_OF_TRAITS
1
NUMBER_OF_EFFECTS
3
OBSERVATION(S)
1
WEIGHT(S)

EFFECTS:
2 1 cross   # effect 1: animal
4 1 cross   # effect 2: herd
3 1 cross   # effect 3: year
RANDOM_RESIDUAL VALUES
100
RANDOM_GROUP
1
RANDOM_TYPE
add_animal
FILE
pedigree.txt
(CO)VARIANCES
50
OPTION
sol se
```


# Project Setup
## Technology Stack
### Recommended Stack:

**Backend**: Python (FastAPI or Flask)

**AI/ML**: LangChain + OpenAI API or local LLM (Llama, Mistral)

**Frontend (Optional)**: Streamlit for quick prototyping or React for production

# Project Structure

```txt
blupf90-agent/
├── app.py
├── agent/
│   ├── __init__.py
│   ├── models.py
│   ├── templates.py
│   ├── blupf90_agent.py
│   └── validator.py
├── templates/
│   ├── basic.txt
│   └── complex.txt
├── requirements.txt
├── streamlit_app.py
└── README.md
```

# Dependencies Installation

```bash
# Create and activate virtual environment
python -m venv venv
source venv/bin/activate  # On Windows: venv\Scripts\activate

# Install required packages
pip install fastapi uvicorn langchain openai pydantic python-dotenv streamlit requests
```

## requirements.txt:

```txt
fastapi==0.104.1
uvicorn==0.24.0
langchain==0.0.346
openai==0.28.1
pydantic==2.5.0
python-dotenv==1.0.0
streamlit==1.28.1
requests==2.31.0
```


# Core Implementation
## 1. Template System (agent/templates.py)
```python
class ParameterTemplates:
    """Templates for different types of BLUPF90 analyses"""
    
    BASIC_ANIMAL_MODEL = """DATAFILE
{datafile}
NUMBER_OF_TRAITS
{num_traits}
NUMBER_OF_EFFECTS
{num_effects}
OBSERVATION(S)
{trait_column}
WEIGHT(S)

EFFECTS:
{effects}
RANDOM_RESIDUAL VALUES
{residual_variance}
RANDOM_GROUP
{random_group}
RANDOM_TYPE
{random_type}
FILE
{pedigree_file}
(CO)VARIANCES
{genetic_variance}
OPTION
sol se
"""
    
    MULTIPLE_TRAIT = """DATAFILE
{datafile}
NUMBER_OF_TRAITS
{num_traits}
TRAITS
{trait_columns}
NUMBER_OF_EFFECTS
{num_effects}
EFFECTS:
{effects}
RANDOM_RESIDUAL VALUES
{residual_matrix}
RANDOM_GROUP
{random_group}
RANDOM_TYPE
{random_type}
FILE
{pedigree_file}
(CO)VARIANCES
{genetic_matrix}
OPTION
sol se
"""
    
    @classmethod
    def get_template(cls, model_type="basic_animal"):
        templates = {
            "basic_animal": cls.BASIC_ANIMAL_MODEL,
            "multiple_trait": cls.MULTIPLE_TRAIT,
        }
        return templates.get(model_type, cls.BASIC_ANIMAL_MODEL)
```

## 2. Data Models (agent/models.py)
```python
from pydantic import BaseModel, Field
from typing import List, Optional
from enum import Enum

class EffectType(str, Enum):
    CROSS = "cross"
    COV = "cov"
    DIAG = "diag"

class RandomType(str, Enum):
    ADD_ANIMAL = "add_animal"
    ADD_SIRE = "add_sire"
    DIAG = "diag"

class Effect(BaseModel):
    column: int = Field(..., description="Column number in data file")
    n_levels: int = Field(..., description="Number of levels (0 for continuous)")
    effect_type: EffectType = Field(..., description="Type of effect")
    description: Optional[str] = None

class BLUPF90Request(BaseModel):
    """Request model for generating parameter file"""
    datafile: str = Field(..., description="Path to data file")
    traits: List[int] = Field(..., description="Columns for traits")
    effects: List[Effect] = Field(..., description="List of effects")
    pedigree_file: str = Field(..., description="Path to pedigree file")
    model_type: str = Field("basic_animal", description="Type of model")
    
    # Variance components
    residual_variance: float = 100.0
    genetic_variance: float = 50.0
    
    # Optional parameters
    weights: Optional[List[int]] = None
    options: List[str] = Field(default_factory=lambda: ["sol", "se"])
    
class BLUPF90Response(BaseModel):
    parameter_file: str
    warnings: List[str] = []
    suggestions: List[str] = []
```

## 3. AI Agent (agent/blupf90_agent.py)
```python
import os
import json
from langchain.chat_models import ChatOpenAI
from langchain.prompts import ChatPromptTemplate
from langchain.schema.output_parser import StrOutputParser
from typing import Dict, Any

class BLUPF90Agent:
    def __init__(self, api_key=None):
        self.llm = ChatOpenAI(
            model="gpt-4",
            temperature=0.1,
            api_key=api_key or os.getenv("OPENAI_API_KEY")
        )
        self.setup_prompts()
    
    def setup_prompts(self):
        self.prompt = ChatPromptTemplate.from_messages([
            ("system", """You are a BLUPF90 expert assistant. Help users create parameter files for genetic analysis.
            
            Available model types:
            1. basic_animal - Single trait animal model
            2. multiple_trait - Multiple correlated traits
            3. repeated_records - Repeated measurements
            4. random_regression - Random regression models
            
            Extract the following information from user requests:
            - Trait columns
            - Effect columns with their types
            - Model type
            - Special requirements
            
            Return JSON format with the structure."""),
            ("human", "{user_input}")
        ])
    
    def parse_user_request(self, user_input: str) -> Dict[str, Any]:
        """Parse natural language request into structured data"""
        chain = self.prompt | self.llm | StrOutputParser()
        result = chain.invoke({"user_input": user_input})
        return json.loads(result)
    
    def generate_parameter_file(self, request_data: Dict[str, Any]) -> str:
        """Generate the actual parameter file from structured data"""
        from .templates import ParameterTemplates
        from .models import BLUPF90Request
        
        # Convert to Pydantic model for validation
        request = BLUPF90Request(**request_data)
        
        # Format effects string
        effects_str = ""
        for i, effect in enumerate(request.effects, 1):
            effects_str += f"{effect.column} {effect.n_levels} {effect.effect_type} # effect {i}: {effect.description}\n"
        
        # Get appropriate template
        template = ParameterTemplates.get_template(request.model_type)
        
        # Fill template
        params = {
            "datafile": request.datafile,
            "num_traits": len(request.traits),
            "trait_column": request.traits[0] if len(request.traits) == 1 else "",
            "trait_columns": " ".join(map(str, request.traits)),
            "num_effects": len(request.effects),
            "effects": effects_str.strip(),
            "residual_variance": request.residual_variance,
            "random_group": 1,
            "random_type": "add_animal",
            "pedigree_file": request.pedigree_file,
            "genetic_variance": request.genetic_variance,
        }
        
        return template.format(**params)
```

# Web Application
## FastAPI Backend (app.py)

```python
from fastapi import FastAPI, HTTPException
from fastapi.responses import PlainTextResponse
from fastapi.middleware.cors import CORSMiddleware
from pydantic import BaseModel
from typing import Optional
from agent.blupf90_agent import BLUPF90Agent
from agent.models import BLUPF90Request, BLUPF90Response
import uvicorn

app = FastAPI(title="BLUPF90 AI Agent")
agent = BLUPF90Agent()

# CORS middleware
app.add_middleware(
    CORSMiddleware,
    allow_origins=["*"],
    allow_methods=["*"],
    allow_headers=["*"],
)

class UserRequest(BaseModel):
    query: str
    datafile: Optional[str] = "data.txt"
    pedigree: Optional[str] = "pedigree.txt"

@app.post("/generate", response_model=BLUPF90Response)
async def generate_parameter_file(request: UserRequest):
    """Generate parameter file from natural language query"""
    try:
        # Parse user query
        parsed_data = agent.parse_user_request(request.query)
        
        # Add file paths
        parsed_data["datafile"] = request.datafile
        parsed_data["pedigree_file"] = request.pedigree
        
        # Generate parameter file
        param_file = agent.generate_parameter_file(parsed_data)
        
        return BLUPF90Response(
            parameter_file=param_file,
            warnings=["Check variance components before running"],
            suggestions=["Consider adding contemporary groups as fixed effects"]
        )
    except Exception as e:
        raise HTTPException(status_code=400, detail=str(e))

@app.get("/template/{model_type}")
async def get_template(model_type: str):
    """Get template for specific model type"""
    from agent.templates import ParameterTemplates
    template = ParameterTemplates.get_template(model_type)
    return {"template": template}

@app.post("/direct")
async def direct_generation(request: BLUPF90Request):
    """Direct generation from structured data"""
    try:
        param_file = agent.generate_parameter_file(request.dict())
        return PlainTextResponse(param_file)
    except Exception as e:
        raise HTTPException(status_code=400, detail=str(e))

if __name__ == "__main__":
    uvicorn.run(app, host="0.0.0.0", port=8000)
```


## Streamlit Frontend (streamlit_app.py)
```python
import streamlit as st
import requests
import json

st.title("🧬 BLUPF90 Parameter File Generator")
st.markdown("Generate renumf90 parameter files using natural language")

# Sidebar for API configuration
with st.sidebar:
    st.header("Configuration")
    api_url = st.text_input("API URL", "http://localhost:8000")
    datafile = st.text_input("Data file", "data.txt")
    pedigree = st.text_input("Pedigree file", "pedigree.txt")

# Main interface
col1, col2 = st.columns(2)

with col1:
    st.subheader("Natural Language Input")
    user_query = st.text_area(
        "Describe your analysis:",
        height=150,
        placeholder="e.g., 'I want to run a single trait animal model for milk yield with animal as random and herd-year-season as fixed effects'"
    )
    
    if st.button("Generate Parameter File", type="primary"):
        if user_query:
            with st.spinner("Generating parameter file..."):
                try:
                    response = requests.post(
                        f"{api_url}/generate",
                        json={
                            "query": user_query,
                            "datafile": datafile,
                            "pedigree": pedigree
                        }
                    )
                    if response.status_code == 200:
                        result = response.json()
                        st.session_state["param_file"] = result["parameter_file"]
                        st.session_state["warnings"] = result["warnings"]
                    else:
                        st.error(f"Error: {response.text}")
                except Exception as e:
                    st.error(f"Connection error: {e}")

with col2:
    st.subheader("Structured Input (Advanced)")
    with st.expander("Fill in details manually"):
        traits = st.text_input("Trait columns (comma-separated)", "1")
        num_effects = st.number_input("Number of effects", min_value=1, value=2)
        
        effects = []
        for i in range(num_effects):
            col1, col2, col3 = st.columns(3)
            with col1:
                col = st.number_input(f"Col {i+1}", min_value=1, value=i+2, key=f"col_{i}")
            with col2:
                levels = st.number_input(f"Levels {i+1}", min_value=0, value=0, key=f"levels_{i}")
            with col3:
                etype = st.selectbox(f"Type {i+1}", ["cross", "cov"], key=f"type_{i}")
            effects.append(f"{col} {levels} {etype}")
        
        if st.button("Generate from structured data"):
            param_content = f"""DATAFILE
{datafile}
NUMBER_OF_TRAITS
{len(traits.split(','))}
NUMBER_OF_EFFECTS
{num_effects}
OBSERVATION(S)
{traits}
WEIGHT(S)

EFFECTS:
{chr(10).join(effects)}
RANDOM_RESIDUAL VALUES
100
RANDOM_GROUP
1
RANDOM_TYPE
add_animal
FILE
{pedigree}
(CO)VARIANCES
50
OPTION
sol se
"""
            st.session_state["param_file"] = param_content

# Display results
if "param_file" in st.session_state:
    st.subheader("Generated Parameter File")
    st.code(st.session_state["param_file"], language="fortran")
    
    # Download button
    st.download_button(
        label="Download Parameter File",
        data=st.session_state["param_file"],
        file_name="renumf90.par",
        mime="text/plain"
    )
    
    if "warnings" in st.session_state and st.session_state["warnings"]:
        st.warning("⚠️ " + "\n".join(st.session_state["warnings"]))
```

# Usage Examples

## Running the Application

```
# 1. Install dependencies
pip install -r requirements.txt

# 2. Set OpenAI API key
export OPENAI_API_KEY="your-key-here"

# 3. Run the FastAPI backend
python app.py

# 4. In another terminal, run Streamlit (optional)
streamlit run streamlit_app.py
```


# API Calls Examples
## Natural Language Request:

```
curl -X POST "http://localhost:8000/generate" \
  -H "Content-Type: application/json" \
  -d '{
    "query": "Single trait animal model for weaning weight with animal random, herd fixed, birth year fixed",
    "datafile": "cattle_data.txt",
    "pedigree": "cattle_ped.txt"
  }'
```

## Direct Structured Request:

```
curl -X POST "http://localhost:8000/direct" \
  -H "Content-Type: application/json" \
  -d '{
    "datafile": "data.txt",
    "traits": [1],
    "effects": [
      {"column": 2, "n_levels": 0, "effect_type": "cross", "description": "animal"},
      {"column": 3, "n_levels": 0, "effect_type": "cross", "description": "herd"}
    ],
    "pedigree_file": "pedigree.txt",
    "model_type": "basic_animal"
  }'
```


# Example Queries for Natural Language Processing

## Basic animal model:

```
"Single trait animal model for milk yield with animal as random effect"
```

## Multiple effects:

```
"Analyze birth weight with animal random, herd fixed, year fixed, and sex fixed"
```

## Multiple traits:

```
"Two-trait analysis for weaning weight and yearling weight with animal covariance"
```

## Complex model:
```
"Repeatability model for milk production with permanent environment effect"
```

# Deployment
## Docker Configuration
### Dockerfile:
```
FROM python:3.9-slim
WORKDIR /app
COPY requirements.txt .
RUN pip install --no-cache-dir -r requirements.txt
COPY . .
CMD ["uvicorn", "app:app", "--host", "0.0.0.0", "--port", "8000"]
```

### docker-compose.yml:
```
version: '3.8'
services:
  blupf90-agent:
    build: .
    ports:
      - "8000:8000"
    environment:
      - OPENAI_API_KEY=${OPENAI_API_KEY}
    volumes:
      - ./data:/app/data
```

## Setup Script
### setup.sh:

```
#!/bin/bash
echo "Setting up BLUPF90 AI Agent..."
echo "================================"

# Create virtual environment
python -m venv venv
source venv/bin/activate

# Install dependencies
pip install -r requirements.txt

# Set up environment
echo "Please configure your environment:"
read -p "OpenAI API Key: " api_key
echo "OPENAI_API_KEY=$api_key" > .env
echo "DATAFILE_PATH=./data" >> .env

# Create directory structure
mkdir -p agent templates data

echo ""
echo "Setup complete!"
echo "=============="
echo "To start the application:"
echo "1. Activate virtual environment: source venv/bin/activate"
echo "2. Run backend: python app.py"
echo "3. Run frontend (optional): streamlit run streamlit_app.py"
echo ""
echo "Access the application at:"
echo "- API: http://localhost:8000"
echo "- Frontend: http://localhost:8501"
```


## Testing the Application

```
# test_agent.py
import sys
import json
sys.path.append('.')
from agent.blupf90_agent import BLUPF90Agent

# Test without API key (will use environment variable)
agent = BLUPF90Agent()

# Test parsing
test_query = "Single trait animal model for milk yield"
result = agent.parse_user_request(test_query)
print("Parsed result:", json.dumps(result, indent=2))

# Test generation
test_data = {
    "datafile": "test_data.txt",
    "traits": [1],
    "effects": [
        {"column": 2, "n_levels": 0, "effect_type": "cross", "description": "animal"},
        {"column": 3, "n_levels": 0, "effect_type": "cross", "description": "herd"}
    ],
    "pedigree_file": "test_ped.txt",
    "model_type": "basic_animal"
}

param_file = agent.generate_parameter_file(test_data)
print("\nGenerated parameter file:")
print(param_file)
```


# Advanced Features Roadmap
- Data Validation: Add checks for data file structure compatibility
- Template Library: Store and retrieve commonly used parameter files
- Variance Component Estimation: Integrate with prior analyses
- Batch Processing: Handle multiple analyses simultaneously
- GUI Data Preview: Visualize data structure before generating
- Export Formats: Support for different BLUPF90 suite programs
- Error Checking: Validate parameter files before returning
- User Authentication: Multi-user support with saved preferences
- Analysis History: Track and revisit previous analyses
- Integration with BLUPF90: Direct execution capability



# Troubleshooting
## Common Issues
### OpenAI API Key Issues:

```text
Error: Invalid API key
Solution: Ensure OPENAI_API_KEY is set in environment variables
Port Conflicts:
```

```text
Error: Address already in use
Solution: Change port in app.py or kill existing process
Import Errors:
```

```text
ModuleNotFoundError
Solution: Ensure all packages are installed and PYTHONPATH is set
Template Generation Issues:
```

```text
KeyError in template formatting
Solution: Check that all required parameters are provided
```

# Conclusion

This implementation provides a complete AI agent for generating BLUPF90 parameter files. The system can:

- Understand natural language requests for genetic analysis
- Generate correctly formatted parameter files
- Validate inputs using Pydantic models
- Provide warnings and suggestions
- Support both web API and interactive UI
- The modular design allows for easy extension to support additional BLUPF90 program options and more complex genetic models.

# Next Steps:

- Customize templates for your specific breeding program needs
- Add support for your organization's data formats
- Integrate with existing data management systems
- Extend to support other programs in the BLUPF90 suite

