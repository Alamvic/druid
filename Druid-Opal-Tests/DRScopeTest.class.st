Class {
	#name : 'DRScopeTest',
	#superclass : 'DRIRTest',
	#category : 'Druid-Opal-Tests',
	#package : 'Druid-Opal-Tests'
}

{ #category : 'test' }
DRScopeTest >> inputClass [

	^ DROpalExamples 
]

{ #category : 'running' }
DRScopeTest >> setUp [

	super setUp.
	compilerCompiler := DRMethodCompilerCompiler new.
]

{ #category : 'tests' }
DRScopeTest >> testMethodNoArgsNoLocals [

	| cfg |
	cfg := self generateDruidIRFor: #empty.
	self assert: cfg scope isEmpty

]

{ #category : 'tests' }
DRScopeTest >> testMethodNoArgsTwoLocals [

	| cfg |
	cfg := self generateDruidIRFor: #simpleMethod.
	
	self assert: cfg scope argumentNames isEmpty.
	self assert: cfg scope tempVarNames equals: #( x y ).
	self assert: cfg scope tempVectorVarNames isEmpty.
]

{ #category : 'tests' }
DRScopeTest >> testMethodOneArgsNoLocals [

	| cfg |
	cfg := self generateDruidIRFor: #returnArgument:.
	
	self assert: cfg scope argumentNames equals: #( arg ).
	self assert: cfg scope tempVarNames isEmpty.
	self assert: cfg scope tempVectorVarNames isEmpty.
]

{ #category : 'tests' }
DRScopeTest >> testMethodOneArgsWithBlockOneLocals [

	| cfg blockCFG |
	cfg := self generateDruidIRFor: #simpleMethodWithBlockReadingArgVariable:.
	blockCFG := cfg messageSends first arguments first blockCFG.
	cfg applyOptimisation: DRCleanTemporaryInstructions.
	
	self assert: blockCFG scope outerScope equals: cfg scope.
	
	self assert: cfg scope argumentNames equals: #( arg ).
	self assert: cfg scope tempVarNames isEmpty.
	self assert: cfg scope tempVectorVarNames isEmpty.
	self assert: cfg scope outerCopiedVarNames equals: #( arg ).
		
	self assert: blockCFG scope argumentNames isEmpty.
	self assert: blockCFG scope tempVarNames equals: #( x ).
	self assert: blockCFG scope tempVectorVarNames isEmpty.
	self assert: blockCFG scope allIncomingCopiedVarNames equals: #( arg ).
]

{ #category : 'tests' }
DRScopeTest >> testMethodTwoArgsOneLocals [

	| cfg |
	cfg := self generateDruidIRFor: #simpleMethodWith1Arg:arg2:.
	
	self assert: cfg scope argumentNames equals: #( argument1 argument2 ).
	self assert: cfg scope tempVarNames equals: #( x ).
	self assert: cfg scope tempVectorVarNames isEmpty.
]

{ #category : 'tests' }
DRScopeTest >> testMethodWithBlockNoArgsOneLocals [

	| cfg blockCFG |
	cfg := self generateDruidIRFor: #simpleMethodWithBlock.
	blockCFG := cfg messageSends first arguments first blockCFG.
	cfg applyOptimisation: DRCleanTemporaryInstructions.
	
	self assert: blockCFG scope outerScope equals: cfg scope.
	
	self assert: cfg scope argumentNames isEmpty.
	self assert: cfg scope tempVarNames equals: #( tmp ).
	self assert: cfg scope tempVectorVarNames isEmpty.
	
	self assert: blockCFG scope argumentNames isEmpty.
	self assert: blockCFG scope tempVarNames equals: #( x ).
	self assert: blockCFG scope tempVectorVarNames isEmpty.
	self assert: blockCFG scope allIncomingCopiedVarNames isEmpty.
]

{ #category : 'tests' }
DRScopeTest >> testMethodWithBlockOneArgsOneLocals [

	| cfg blockCFG |
	cfg := self generateDruidIRFor: #simpleMethodWithBlockWithArg.
	blockCFG := cfg messageSends first arguments first blockCFG.
	cfg applyOptimisation: DRCleanTemporaryInstructions.
	
	self assert: blockCFG scope outerScope equals: cfg scope.
	
	self assert: cfg scope isEmpty.
	
	self assert: blockCFG scope argumentNames equals: #( arg ).
	self assert: blockCFG scope tempVarNames equals: #( x ).
	self assert: blockCFG scope tempVectorVarNames isEmpty.
	self assert: blockCFG scope allIncomingCopiedVarNames isEmpty.
]

{ #category : 'tests' }
DRScopeTest >> testMethodWithNestedBlocksOneLocals [

	| cfg blockCFG innerBlockCFG |
	cfg := self generateDruidIRFor: #methodBlockNested2ReadingOuterTemp.
	blockCFG := cfg messageSends first arguments first blockCFG.
	innerBlockCFG := blockCFG messageSends first arguments first blockCFG.
	cfg applyOptimisation: DRCleanTemporaryInstructions.
	
	self assert: blockCFG scope outerScope equals: cfg scope.
	self assert: innerBlockCFG scope outerScope equals: blockCFG scope.
	
	self assert: cfg scope argumentNames isEmpty.
	self assert: cfg scope tempVectorVarNames isEmpty.
	self assert: cfg scope outerCopiedVarNames equals: #( temp ).
		
	self assert: blockCFG scope argumentNames isEmpty.
	self assert: blockCFG scope tempVarNames equals: #( x ).
	self assert: blockCFG scope tempVectorVarNames isEmpty.
	self assert: blockCFG scope allIncomingCopiedVarNames equals: #( temp ).
	
	self assert: innerBlockCFG scope argumentNames isEmpty.
	self assert: innerBlockCFG scope tempVarNames equals: #( y ).
	self assert: innerBlockCFG scope tempVectorVarNames isEmpty.
	self assert: blockCFG scope allIncomingCopiedVarNames equals: #( temp ).
]
