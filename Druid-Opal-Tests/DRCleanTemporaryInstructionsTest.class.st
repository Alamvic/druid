Class {
	#name : 'DRCleanTemporaryInstructionsTest',
	#superclass : 'DRBytecodeGeneratorTest',
	#category : 'Druid-Opal-Tests',
	#package : 'Druid-Opal-Tests'
}

{ #category : 'tests' }
DRCleanTemporaryInstructionsTest >> testArgumentIsCopied [

	self assertCompilationNoInlineFor: #simpleMethodWithBlockReadingArgVariable: fromClass: DROpalExamples arguments: {0}.
]

{ #category : 'tests' }
DRCleanTemporaryInstructionsTest >> testArgumentNotInVector [

	self assertCompilationNoInlineFor: #simpleMethodWith1Arg: fromClass: DROpalExamples arguments: {0}.
]

{ #category : 'tests' }
DRCleanTemporaryInstructionsTest >> testConditionalStoreAfterIsVectorWithCondition [

	"nested blocks"
	self skip.
	self assertCompilationNoInlineFor: #methodBlockTempConditionalWritingAfter fromClass: DROpalExamples arguments: {}.
]

{ #category : 'tests' }
DRCleanTemporaryInstructionsTest >> testStoreAfterIsVector [

	self assertCompilationNoInlineFor: #methodBlockTempWritingAfter fromClass: DROpalExamples arguments: {}.
]

{ #category : 'tests' }
DRCleanTemporaryInstructionsTest >> testStoreAfterIsVectorWithCondition [

	"nested blocks"
	self skip.
	self assertCompilationNoInlineFor: #methodBlockConditionTempWritingAfter fromClass: DROpalExamples arguments: {}.
]

{ #category : 'tests' }
DRCleanTemporaryInstructionsTest >> testStoreBeforeIsCopied [

	self assertCompilationNoInlineFor: #methodBlockTempCopied fromClass: DROpalExamples arguments: {}.
]

{ #category : 'tests' }
DRCleanTemporaryInstructionsTest >> testStoreInsideIsVector [

	self assertCompilationNoInlineFor: #methodBlockTempWritingInside fromClass: DROpalExamples arguments: {}.
]
