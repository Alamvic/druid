Class {
	#name : 'DRCollapseTempVectorsTest',
	#superclass : 'DRBytecodeGeneratorTest',
	#category : 'Druid-Opal-Tests',
	#package : 'Druid-Opal-Tests'
}

{ #category : 'tests' }
DRCollapseTempVectorsTest >> generateIRFor: aSelector [

	^ DRMethodCompilerCompiler new generateDruidIRFor:
		  (DROpalExamples lookupSelector: aSelector)
]

{ #category : 'tests' }
DRCollapseTempVectorsTest >> generateInlineIRFor: aSelector [

	| compiler |
	compiler := DRMethodCompilerCompiler new.
	compiler irGenerator: DRMethodIRGenerator new.
	compiler irGenerator typeSystem: DRCustomisationTypeSystem new.
	^ compiler generateDruidIRFor:
		  (DROpalExamples lookupSelector: aSelector)
]

{ #category : 'transforming' }
DRCollapseTempVectorsTest >> inline: aDRMessageSend [

	DRInline new inline: aDRMessageSend
]

{ #category : 'tests' }
DRCollapseTempVectorsTest >> testArgumentIsCopied [

	self assertCompilationNoInlineFor: #simpleMethodWithBlockReadingArgVariable: fromClass: DROpalExamples arguments: {0}.
]

{ #category : 'tests' }
DRCollapseTempVectorsTest >> testArgumentNotInVector [

	self assertCompilationNoInlineFor: #simpleMethodWith1Arg: fromClass: DROpalExamples arguments: {0}.
]

{ #category : 'tests' }
DRCollapseTempVectorsTest >> testConditionalStoreAfterIsVectorWithCondition [

	self assertCompilationNoInlineFor: #methodBlockTempConditionalWritingAfter fromClass: DROpalExamples arguments: {}.
]

{ #category : 'tests' }
DRCollapseTempVectorsTest >> testMethodOneArgsWithBlockOneLocals [

	| cfg blockCFG |
	cfg := self generateIRFor: #simpleMethodWithBlockReadingArgVariable:.
	blockCFG := cfg messageSends first arguments first blockCFG.
	cfg applyOptimisation: DRCollapseTempVectors.

	self assert: blockCFG scope outerScope equals: cfg scope.

	self assert: cfg scope argumentNames equals: #( arg ).
	self assert: cfg scope tempVarNames isEmpty.
	self assert: cfg scope tempVectorVarNames isEmpty.
	self assert: cfg scope outerCopiedVarNames equals: #( arg ).

	self assert: blockCFG scope argumentNames isEmpty.
	self assert: blockCFG scope tempVarNames equals: #( x ).
	self assert: blockCFG scope tempVectorVarNames isEmpty.
	self
		assert: blockCFG scope allIncomingCopiedVarNames
		equals: #( arg )
]

{ #category : 'tests' }
DRCollapseTempVectorsTest >> testMethodWithBlockNoArgsOneLocals [

	| cfg blockCFG |
	cfg := self generateIRFor: #simpleMethodWithBlock.
	blockCFG := cfg messageSends first arguments first blockCFG.
	cfg applyOptimisation: DRCollapseTempVectors.

	self assert: blockCFG scope outerScope equals: cfg scope.

	self assert: cfg scope argumentNames isEmpty.
	self assert: cfg scope tempVarNames equals: #( tmp ).
	self assert: cfg scope tempVectorVarNames isEmpty.

	self assert: blockCFG scope argumentNames isEmpty.
	self assert: blockCFG scope tempVarNames equals: #( x ).
	self assert: blockCFG scope tempVectorVarNames isEmpty.
	self assert: blockCFG scope allIncomingCopiedVarNames isEmpty
]

{ #category : 'tests' }
DRCollapseTempVectorsTest >> testMethodWithBlockOneArgsOneLocals [

	| cfg blockCFG |
	cfg := self generateIRFor: #simpleMethodWithBlockWithArg.
	blockCFG := cfg messageSends first arguments first blockCFG.
	cfg applyOptimisation: DRCollapseTempVectors.

	self assert: blockCFG scope outerScope equals: cfg scope.

	self assert: cfg scope isEmpty.

	self assert: blockCFG scope argumentNames equals: #( arg ).
	self assert: blockCFG scope tempVarNames equals: #( x ).
	self assert: blockCFG scope tempVectorVarNames isEmpty.
	self assert: blockCFG scope allIncomingCopiedVarNames isEmpty
]

{ #category : 'tests' }
DRCollapseTempVectorsTest >> testMethodWithNestedBlocksOneLocals [

	| cfg blockCFG innerBlockCFG |
	cfg := self generateIRFor: #methodBlockNested2ReadingOuterTemp.
	blockCFG := cfg messageSends first arguments first blockCFG.
	innerBlockCFG := blockCFG messageSends first arguments first blockCFG.
	cfg applyOptimisation: DRCollapseTempVectors.

	self assert: blockCFG scope outerScope equals: cfg scope.
	self assert: innerBlockCFG scope outerScope equals: blockCFG scope.

	self assert: cfg scope argumentNames isEmpty.
	self assert: cfg scope tempVectorVarNames isEmpty.
	self assert: cfg scope outerCopiedVarNames equals: #( temp ).

	self assert: blockCFG scope argumentNames isEmpty.
	self assert: blockCFG scope tempVarNames equals: #( x ).
	self assert: blockCFG scope tempVectorVarNames isEmpty.
	self
		assert: blockCFG scope allIncomingCopiedVarNames
		equals: #( temp ).

	self assert: innerBlockCFG scope argumentNames isEmpty.
	self assert: innerBlockCFG scope tempVarNames equals: #( y ).
	self assert: innerBlockCFG scope tempVectorVarNames isEmpty.
	self
		assert: blockCFG scope allIncomingCopiedVarNames
		equals: #( temp )
]

{ #category : 'tests' }
DRCollapseTempVectorsTest >> testStoreAfterIsVector [

	self assertCompilationNoInlineFor: #methodBlockTempWritingAfter fromClass: DROpalExamples arguments: {}.
]

{ #category : 'tests' }
DRCollapseTempVectorsTest >> testStoreAfterIsVectorWithCondition [

	self assertCompilationNoInlineFor: #methodBlockConditionTempWritingAfter fromClass: DROpalExamples arguments: {}.
]

{ #category : 'tests' }
DRCollapseTempVectorsTest >> testStoreBeforeIsCopied [

	self assertCompilationNoInlineFor: #methodBlockTempCopied fromClass: DROpalExamples arguments: {}.
]

{ #category : 'tests' }
DRCollapseTempVectorsTest >> testStoreInsideIsVector [

	self assertCompilationNoInlineFor: #methodBlockTempWritingInside fromClass: DROpalExamples arguments: {}.
]
