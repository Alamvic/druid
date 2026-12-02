Class {
	#name : 'DRScope',
	#superclass : 'Object',
	#instVars : [
		'tempVars',
		'id',
		'node',
		'outerScope',
		'inlinedScopes',
		'arguments',
		'initInstruction',
		'returnInstruction',
		'tempVectorVars',
		'outerCopiedVars'
	],
	#category : 'Druid-Opal-IR',
	#package : 'Druid-Opal',
	#tag : 'IR'
}

{ #category : 'query' }
DRScope >> addArgumentIntoCopied: argName [
	
	| argToAdd |
	(outerCopiedVars anySatisfy: [ :var | var name = argName ]) ifTrue: [ ^ self ].

	argToAdd := arguments
		detect: [ :var | var name = argName ]
		ifNone: [
			(tempVars anySatisfy: [ :var | var name = argName ])
				ifTrue: [ ^ self moveTempIntoCopied: argName ].
			self error: 'Argument not found in scope: ' ].

	outerCopiedVars add: argToAdd
	
]

{ #category : 'configure' }
DRScope >> addArgumentVariables: variables [

	arguments addAll: variables
]

{ #category : 'configure' }
DRScope >> addInlinedScope: aDRScope [ 

	self assert: aDRScope outerScope = self.

	inlinedScopes add: aDRScope 
]

{ #category : 'configure' }
DRScope >> addTempNames: names [

	tempVars addAll:
		(names collect: [ :name | TemporaryVariable named: name ])
]

{ #category : 'configure' }
DRScope >> addTempVariables: variables [ 

	tempVars addAll: variables
]

{ #category : 'query' }
DRScope >> addToScopeList: alreadyComputed [

	(alreadyComputed includes: self) ifTrue: [ ^ alreadyComputed ].

	alreadyComputed add: self.
	self inlinedScopes do: [ :e |
		e addToScopeList: alreadyComputed ]
]

{ #category : 'query' }
DRScope >> allIncomingCopiedVarNames [
	"All outer copied variables and outer temp vectors that this scope receives from enclosing scopes"

	outerScope ifNil: [ ^ #(  ) ].
	^ (outerScope allIncomingCopiedVarNames
		, outerScope outerCopiedVarNames
		, outerScope definedTempVectors keys) asArray
]

{ #category : 'query' }
DRScope >> allTempsWithOuterTemps [

	^ self tempVectorVarNames , self copiedVars values flattened
]

{ #category : 'query' }
DRScope >> argumentNames [

	^ arguments collect: [ :v | v name ] as: Array
]

{ #category : 'query' }
DRScope >> copiedVarNames [ 
	
	^ self copiedVars keys
]

{ #category : 'query' }
DRScope >> copiedVars [
	
	self outerScope ifNil: [ ^ OrderedDictionary new ].

	^ self outerScope copiedVars, self outerScope definedTempVectors
]

{ #category : 'query' }
DRScope >> defineTempVector [

	| tempVec |
	tempVec := self tempVectorVarNames
		           ifEmpty: [ {  } ]
		           ifNotEmpty: [ :temps |
		           { (self tempVectorName -> temps) } ].

	^ tempVec asOrderedDictionary
]

{ #category : 'query' }
DRScope >> definedTempVectors [

	^ self defineTempVector", self inlinedTempVectors"
]

{ #category : 'testing' }
DRScope >> hasTempVector [

	^ true
]

{ #category : 'accessing' }
DRScope >> homeScope [

	outerScope ifNil: [ ^ self ].
	^ outerScope homeScope
]

{ #category : 'accessing' }
DRScope >> id [

	^ id
]

{ #category : 'accessing' }
DRScope >> id: anObject [

	id := anObject
]

{ #category : 'accessing' }
DRScope >> initInstruction [
	^ initInstruction
]

{ #category : 'accessing' }
DRScope >> initInstruction: aDRInitializeScope [

	initInstruction := aDRInitializeScope
]

{ #category : 'initialization' }
DRScope >> initialize [

	arguments := OrderedCollection new.
	tempVars := OrderedCollection new.
	inlinedScopes := OrderedCollection new.
	tempVectorVars := OrderedCollection new.
	outerCopiedVars := OrderedCollection new.

	id := 0
]

{ #category : 'accessing' }
DRScope >> inlinedScopes [

	^ inlinedScopes
]

{ #category : 'testing' }
DRScope >> isEmpty [

	arguments isEmpty ifFalse: [ ^ false ].
	tempVars isEmpty ifFalse: [ ^ false ].
	^ true
]

{ #category : 'testing' }
DRScope >> isInTempVector: varName [

	^ tempVectorVars anySatisfy: [ :var | var name = varName ]
]

{ #category : 'testing' }
DRScope >> isSend [

	^ node isMessageSend
]

{ #category : 'query' }
DRScope >> lookupScopeDefining: aVariable [

	^ self lookupScopeDefining: aVariable ifNone: [ self unexplored ]
]

{ #category : 'query' }
DRScope >> lookupScopeDefining: aVariable ifNone: noneBlock [
	
	(((tempVars includes: aVariable) or: [ arguments includes: aVariable ]) or: 
	[ aVariable class == PrimitiveErrorVariable  and: [self tempVarNames includes: aVariable name]]) "for the case of primitive error variable"
		ifTrue: [ ^ self ].

	^ outerScope
		  ifNotNil: [ :os |
			  os lookupScopeDefining: aVariable ifNone: [
				  noneBlock cull: aVariable.
				  ^ self ] ]
		  ifNil: [
			  noneBlock cull: aVariable.
			  self ]
]

{ #category : 'query' }
DRScope >> lookupScopeForNode: anOCNode [

	node = anOCNode ifTrue: [ ^ self ].
	^ outerScope ifNotNil: [ :scope | scope lookupScopeForNode: anOCNode ]
]

{ #category : 'query' }
DRScope >> moveTempIntoCopied: tempName [
	
	| varToMove |
	
	(outerCopiedVars anySatisfy: [ :var | var name = tempName ]) ifTrue: [ ^ self ].
		
	varToMove := tempVars 
		detect: [ :var | var name = tempName ]
		ifNone: [ self error ].

	tempVars remove: varToMove.
	outerCopiedVars add: varToMove.
	
]

{ #category : 'query' }
DRScope >> moveTempIntoTempVector: tempName [
	
	| varToMove |
	
	(tempVectorVars anySatisfy: [ :var | var name = tempName ]) ifTrue: [ ^ self ].
		
	varToMove := tempVars 
		detect: [ :var | var name = tempName ]
		ifNone: [ self error ].

	tempVars remove: varToMove.
	tempVectorVars add: varToMove.
	
]

{ #category : 'accessing' }
DRScope >> node [

	^ node
]

{ #category : 'accessing' }
DRScope >> node: anObject [

	node := anObject
]

{ #category : 'accessing' }
DRScope >> outerCopiedVarNames [

	^ outerCopiedVars collect: [ :v | v name ] as: Array
]

{ #category : 'accessing' }
DRScope >> outerCopiedVars [

	^ outerCopiedVars
]

{ #category : 'accessing' }
DRScope >> outerCopiedVars: anObject [

	outerCopiedVars := anObject
]

{ #category : 'accessing' }
DRScope >> outerScope [

	^ outerScope
]

{ #category : 'accessing' }
DRScope >> outerScope: aScope [
	
	outerScope := aScope.
]

{ #category : 'removing' }
DRScope >> removeVariableNamed: name [ 

	tempVars removeAllSuchThat: [ :temp | temp name = name ]
]

{ #category : 'configure' }
DRScope >> renameVariableNamed: oldName to: newName [

	| index |
	
	index := tempVars findFirst: [ :var | var name = oldName ].
	index > 0 ifTrue: [
		tempVars at: index put: (TemporaryVariable named: newName) ]
]

{ #category : 'accessing' }
DRScope >> returnInstruction [
	^ returnInstruction
]

{ #category : 'accessing' }
DRScope >> returnInstruction: aDRFrameReturn [

	returnInstruction := aDRFrameReturn
]

{ #category : 'accessing' }
DRScope >> rootScope [

	outerScope ifNil: [ ^ self ].
	^ outerScope rootScope
]

{ #category : 'accessing' }
DRScope >> selector [

	node isBlock ifTrue: [ ^ '[ ]' "??" ].

	^ node selector 
]

{ #category : 'query' }
DRScope >> tempVarNames [

	^ tempVars collect: [ :v | v name ] as: Array
]

{ #category : 'query' }
DRScope >> tempVectorName [
	"the name of the tempVector is not a valid name of a temp variable
	 This way we avoid name clashes "
	| parent |
	parent := outerScope ifNotNil: [ outerScope id asString ] ifNil: [ '0' ].
	^parent, 'vector', id asString
]

{ #category : 'query' }
DRScope >> tempVectorVarNames [ 
	
	^ tempVectorVars collect: [ :v | v name ] as: Array 
]

{ #category : 'accessing' }
DRScope >> tempVectorVars [

	^ tempVectorVars
]

{ #category : 'testing' }
DRScope >> wasMethodInlined [

	outerScope ifNil: [ ^ false ].
	node isMethod ifFalse: [ ^ outerScope wasMethodInlined ].
	
	"If we arrive to a method scope and it's not the last one, it was inlined"
	self assert: outerScope node isMessageSend.
	^ true
]

{ #category : 'query' }
DRScope >> withAllInlinedScopes [
	
	| scopes |
	scopes := OrderedCollection new.
	self addToScopeList: scopes.
	^ scopes
]
