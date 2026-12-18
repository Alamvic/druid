Class {
	#name : 'DRCompilationReporter',
	#superclass : 'Object',
	#instVars : [
		'packageName',
		'ignoredSelectors'
	],
	#category : 'Druid-Opal-Report',
	#package : 'Druid-Opal',
	#tag : 'Report'
}

{ #category : 'instance creation' }
DRCompilationReporter class >> onPackageNamed: aSymbol [

	                ^ self new
		                  packageName: aSymbol;
		                  yourself
]

{ #category : 'running' }
DRCompilationReporter >> ignoredSelectors [

	                ^ ignoredSelectors ifNil: [ #(  ) ]
]

{ #category : 'running' }
DRCompilationReporter >> ignoredSelectors: aCollection [

	                ignoredSelectors := aCollection
]

{ #category : 'running' }
DRCompilationReporter >> packageName [

	                ^ packageName
]

{ #category : 'running' }
DRCompilationReporter >> packageName: aSymbol [

	                packageName := aSymbol asSymbol
]

{ #category : 'running' }
DRCompilationReporter >> report [

	                ^ self run
]

{ #category : 'running' }
DRCompilationReporter >> run [

	                | dropalPackageName classes classReports failures |
	                dropalPackageName := (self packageName , '-Druid')
		                                     asSymbol.
	                (PackageOrganizer default hasPackage:
		                 dropalPackageName) ifTrue: [
			                (PackageOrganizer default packageNamed:
				                 dropalPackageName) removeFromSystem ].

	                classes := self packageName asPackage definedClasses
		                           asArray sorted: [ :a :b |
		                           a name <= b name ].
	                classReports := OrderedCollection new.
	                failures := OrderedCollection new.

	                classes do: [ :class |
			                | oldName newClassName newClass superclass slots sharedVariables tag pkgName newPackageName ok fail |
			                oldName := class name.
			                newClassName := (#DR , oldName) asSymbol.
			                (self class environment includesKey: newClassName)
				                ifTrue: [
				                (self class environment at: newClassName)
					                removeFromSystem ].

			                superclass := class superclass.
			                slots := class slots collect: [ :slot | slot name ].
			                sharedVariables := class classVariables collect: [
				                                   :slot | slot name ].
			                tag := class packageTag.
			                pkgName := class package name.
			                newPackageName := pkgName , '-Druid'.
			                newClass := (superclass << newClassName)
				                            slots: slots;
				                            tag: tag;
				                            sharedVariables: sharedVariables;
				                            package: newPackageName;
				                            install.
			                class class slots do: [ :slot |
				                newClass class addSlot: slot copy ].

			                ok := 0.
			                fail := 0.
			                (class selectors asSortedCollection
				                 copyWithoutAll: self ignoredSelectors) do: [ :sel |
					                [
						                DROpalCompiler
							                recompile: sel
							                from: class
							                to: newClass.
						                ok := ok + 1 ]
						                on: Error
						                do: [ :ex |
								                fail := fail + 1.
								                failures add: (Dictionary new
										                 at: #className put: class name asString;
										                 at: #selector put: sel asString;
										                 at: #error
										                 put: (String streamContents: [ :s |
														                  s
															                  nextPutAll: ex class name asString;
															                  nextPutAll: ': ';
															                  nextPutAll:
																                  (ex messageText ifNil: [ '' ])
																	                  asString ]);
										                 yourself).
								                DROpalCompiler
									                copyMethod: sel
									                from: class
									                to: newClass ] ].
			                self ignoredSelectors do: [ :sel |
				                DROpalCompiler
					                copyMethod: sel
					                from: class
					                to: newClass ].
			                class class selectors do: [ :sel |
				                DROpalCompiler
					                copyMethod: sel
					                from: class class
					                to: newClass class ].
			                classReports add: (Dictionary new
					                 at: #className put: class name asString;
					                 at: #total put: class selectors size;
					                 at: #compiled put: ok;
					                 at: #failed put: fail;
					                 yourself) ].

	                dropalPackageName asPackage methods do: [ :m |
		                DROpalCompiler
			                patchLiteralsIn: m
			                from: self packageName asPackage ].

	                ^ DRCompilationResult new
		                  packageName: self packageName;
		                  classReports: classReports asArray;
		                  methodFailures: failures asArray;
		                  yourself
]
