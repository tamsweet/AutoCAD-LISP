;;; ============================================================================
;;; SPRINKLER_DISP.LSP
;;; AutoCAD LISP Routine for Sprinkler Displacement Analysis and CSV Export
;;; ============================================================================
;;; Description:
;;;   This routine identifies specific pipe lines and four sprinkler blocks,
;;;   validates ZoneId consistency and 2-meter proximity rules, calculates
;;;   displacement data, and exports a comprehensive report to CSV.
;;;
;;; Requirements:
;;;   - AutoCAD 2026 or compatible with Visual LISP support
;;;   - Drawing units must be in millimeters
;;;
;;; Command: SPRINKLER_DISP
;;; Output: Sprinkler_Displacement_Report.csv in the drawing directory
;;; ============================================================================

(vl-load-com) ; Load Visual LISP extensions for ActiveX support

;;; ============================================================================
;;; GLOBAL CONSTANTS
;;; ============================================================================

;; Target pipe layer names
(setq *PIPE-LAYERS* '("L-PIPE-LATL-HD12_50mm" "L-PIPE-LATL-HD12_32mm"))

;; Target sprinkler block names (case-sensitive)
(setq *SPRINKLER-BLOCKS*
  '(
    "SPR-SPRtvfirydme4n3-0-360-43.96-0-10000361" ; Reference Sprinkler (index 0)
    "SPR-SPRtvfirydme4n3-0-360-36.09-0-10000361"
    "SPR-SPRtvfirydme4n3-0-360-39.37-0-10000361"
    "SPR-SPRu34ahdx9lzd9-0-180-39.7-0-10000362"
  )
)

;; Validation threshold (2 meters = 2000 mm)
(setq *MAX-OFFSET-MM* 2000.0)

;; Decimal precision for output
(setq *DECIMAL-PRECISION* 2)

;;; ============================================================================
;;; HELPER FUNCTIONS
;;; ============================================================================

;;; ----------------------------------------------------------------------------
;;; Function: RTOS-FIXED
;;; Purpose: Convert real number to string with fixed decimal places
;;; Arguments:
;;;   num - Real number to convert
;;;   prec - Number of decimal places
;;; Returns: Formatted string
;;; ----------------------------------------------------------------------------
(defun RTOS-FIXED (num prec / )
  (rtos num 2 prec)
)

;;; ----------------------------------------------------------------------------
;;; Function: GET-BLOCK-INSERTION-POINT
;;; Purpose: Extract 2D insertion point (X, Y) from a block reference in WCS
;;; Arguments:
;;;   blkObj - VLA object of block reference
;;; Returns: List of (x y) coordinates in WCS
;;; ----------------------------------------------------------------------------
(defun GET-BLOCK-INSERTION-POINT (blkObj / insPt)
  (setq insPt (vlax-get blkObj 'InsertionPoint))
  ;; Return only X and Y coordinates (ignore Z for 2D calculations)
  (list (car insPt) (cadr insPt))
)

;;; ----------------------------------------------------------------------------
;;; Function: GET-ZONEID-ATTRIBUTE
;;; Purpose: Extract ZoneId attribute value from a block reference
;;; Arguments:
;;;   blkObj - VLA object of block reference
;;; Returns: Attribute value string or "N/A" if not found
;;; ----------------------------------------------------------------------------
(defun GET-ZONEID-ATTRIBUTE (blkObj / attributes attObj tagFound zoneIdVal)
  (setq zoneIdVal "N/A")
  (setq tagFound nil)
  
  ;; Get attributes collection from the block
  (setq attributes (vlax-invoke blkObj 'GetAttributes))
  
  ;; Iterate through attributes to find ZoneId tag
  (vlax-for attObj attributes
    (if (= (strcase (vlax-get attObj 'TagString)) "ZONEID")
      (progn
        (setq zoneIdVal (vlax-get attObj 'TextString))
        (setq tagFound t)
      )
    )
  )
  
  ;; Return value or N/A if not found
  (if (or (null zoneIdVal) (= zoneIdVal ""))
    "N/A"
    zoneIdVal
  )
)

;;; ----------------------------------------------------------------------------
;;; Function: CALC-PERPENDICULAR-DISTANCE
;;; Purpose: Calculate shortest perpendicular distance from point to line
;;; Arguments:
;;;   pt - List of (x y) point coordinates
;;;   lineObj - VLA object of LINE entity
;;; Returns: Perpendicular distance in drawing units (mm)
;;; ----------------------------------------------------------------------------
(defun CALC-PERPENDICULAR-DISTANCE (pt lineObj / closestPt dist)
  ;; Get closest point on the line to the given point
  (setq closestPt (vlax-curve-getClosestPointTo lineObj (vlax-3d-point pt)))
  
  ;; Calculate Euclidean distance between the point and closest point on line
  (setq dist (distance pt (vlax-safearray->list (vlax-variant-value closestPt))))
  
  dist
)

;;; ----------------------------------------------------------------------------
;;; Function: FIND-NEAREST-PIPE
;;; Purpose: Find the nearest pipe line and calculate lateral offset
;;; Arguments:
;;;   pt - List of (x y) point coordinates (sprinkler insertion point)
;;;   pipeList - List of VLA pipe line objects
;;; Returns: List of (nearestPipeObj layerName offset) or nil if no pipes
;;; ----------------------------------------------------------------------------
(defun FIND-NEAREST-PIPE (pt pipeList / minDist nearestPipe nearestLayer currentDist pipeObj layerName result)
  (if (null pipeList)
    (nil)
    (progn
      (setq minDist 1e99) ; Initialize with very large value
      (setq nearestPipe nil)
      (setq nearestLayer nil)
      
      ;; Iterate through all pipes to find minimum distance
      (foreach pipeObj pipeList
        (setq currentDist (CALC-PERPENDICULAR-DISTANCE pt pipeObj))
        (if (< currentDist minDist)
          (progn
            (setq minDist currentDist)
            (setq nearestPipe pipeObj)
            (setq nearestLayer (vlax-get pipeObj 'Layer))
          )
        )
      )
      
      (list nearestPipe nearestLayer minDist)
    )
  )
)

;;; ----------------------------------------------------------------------------
;;; Function: CALC-DISPLACEMENT
;;; Purpose: Calculate 2D Euclidean distance between two points
;;; Arguments:
;;;   pt1 - List of (x y) first point
;;;   pt2 - List of (x y) second point
;;; Returns: Distance in drawing units (mm)
;;; ----------------------------------------------------------------------------
(defun CALC-DISPLACEMENT (pt1 pt2 / )
  (distance pt1 pt2)
)

;;; ----------------------------------------------------------------------------
;;; Function: ALL-SAME-ZONEID
;;; Purpose: Check if all ZoneId values are identical
;;; Arguments:
;;;   zoneIdList - List of ZoneId strings
;;; Returns: T if all match and none are "N/A", nil otherwise
;;; ----------------------------------------------------------------------------
(defun ALL-SAME-ZONEID (zoneIdList / firstId allMatch)
  ;; Filter out any "N/A" values - if any exist, return nil
  (if (member "N/A" zoneIdList)
    (nil)
    (progn
      (setq firstId (car zoneIdList))
      (setq allMatch t)
      
      ;; Compare each ZoneId to the first one
      (foreach zid zoneIdList
        (if (/= zid firstId)
          (setq allMatch nil)
        )
      )
      
      allMatch
    )
  )
)

;;; ----------------------------------------------------------------------------
;;; Function: SELECT-PIPES
;;; Purpose: Select all LINE entities on target pipe layers
;;; Arguments: None
;;; Returns: Selection set of pipe lines or nil if none found
;;; ----------------------------------------------------------------------------
(defun SELECT-PIPES ( / ss pipeLayers filterList i layerStr)
  ;; Build layer filter string (comma-separated for OR condition)
  (setq layerStr "")
  (foreach layer *PIPE-LAYERS*
    (if (= layerStr "")
      (setq layerStr layer)
      (setq layerStr (strcat layerStr "," layer))
    )
  )
  
  ;; Create selection filter for LINE entities on target layers
  (setq filterList (list '(0 . "LINE") (cons 8 layerStr)))
  
  ;; Select all matching entities in Model Space
  (setq ss (ssget "_X" filterList))
  
  ;; Return selection set or nil
  (if (and ss (> (sslength ss) 0))
    ss
    nil
  )
)

;;; ----------------------------------------------------------------------------
;;; Function: FIND-BLOCK-BY-NAME
;;; Purpose: Find a block reference by its exact name in Model Space
;;; Arguments:
;;;   blockName - Exact block name (case-sensitive)
;;; Returns: VLA object of block or nil if not found
;;; ----------------------------------------------------------------------------
(defun FIND-BLOCK-BY-NAME (blockName / doc mspace blkObj foundBlock)
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))
  (setq mspace (vla-get-ModelSpace doc))
  (setq foundBlock nil)
  
  ;; Iterate through all entities in Model Space
  (vlax-for blkObj mspace
    (if (and
          (= (vla-get-ObjectName blkObj) "AcDbBlockReference")
          (= (vla-get-EffectiveName blkObj) blockName)
        )
      (setq foundBlock blkObj)
    )
  )
  
  foundBlock
)

;;; ----------------------------------------------------------------------------
;;; Function: WRITE-CSV-REPORT
;;; Purpose: Generate CSV report file with sprinkler data
;;; Arguments:
;;;   reportData - List of association lists containing sprinkler data
;;;   dwgPrefix - Drawing directory path
;;; Returns: T if successful, nil if failed
;;; ----------------------------------------------------------------------------
(defun WRITE-CSV-REPORT (reportData dwgPrefix / csvPath fileHandle header rowData)
  ;; Construct full CSV file path
  (setq csvPath (strcat dwgPrefix "Sprinkler_Displacement_Report.csv"))
  
  ;; Attempt to open file for writing
  (setq fileHandle (open csvPath "w"))
  
  (if (null fileHandle)
    (progn
      (princ (strcat "\nERROR: Failed to create CSV file: " csvPath))
      (nil)
    )
    (progn
      ;; Write CSV header
      (setq header "Sprinkler Name,ZoneId,X Coordinate,Y Coordinate,Nearest Pipe Layer,Lateral Offset (mm),Displacement from Reference (mm),Validation Status")
      (write-line header fileHandle)
      
      ;; Write data rows
      (foreach row reportData
        (setq rowData
          (strcat
            "\"" (cdr (assoc 'name row)) "\","
            "\"" (cdr (assoc 'zoneid row)) "\","
            (RTOS-FIXED (cdr (assoc 'x row)) *DECIMAL-PRECISION*) ","
            (RTOS-FIXED (cdr (assoc 'y row)) *DECIMAL-PRECISION*) ","
            "\"" (cdr (assoc 'layer row)) "\","
            (RTOS-FIXED (cdr (assoc 'offset row)) *DECIMAL-PRECISION*) ","
            (RTOS-FIXED (cdr (assoc 'displacement row)) *DECIMAL-PRECISION*) ","
            "\"" (cdr (assoc 'status row)) "\""
          )
        )
        (write-line rowData fileHandle)
      )
      
      ;; Close file
      (close fileHandle)
      
      ;; Success message
      (princ (strcat "\nCSV report generated: " csvPath))
      t
    )
  )
)

;;; ============================================================================
;;; MAIN COMMAND FUNCTION
;;; ============================================================================

;;; ----------------------------------------------------------------------------
;;; Command: C:SPRINKLER_DISP
;;; Purpose: Main entry point for sprinkler displacement analysis
;;; ----------------------------------------------------------------------------
(defun C:SPRINKLER_DISP ( / doc mspace pipeSS pipeList sprinklerObjs sprinklerData
                            refPt otherPts zoneIdList offsetList allValid
                            validationFailed reason reportData i blkObj blkName
                            insPt zoneId nearestInfo nearestLayer lateralOffset
                            displacement calcDisplacements statusMsg)
  
  (princ "\n=== SPRINKLER DISPLACEMENT ANALYSIS ===")
  (princ "\nLoading data...")
  
  ;; Get document and model space references
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))
  (setq mspace (vla-get-ModelSpace doc))
  
  ;; -------------------------------------------------------------------------
  ;; STEP 1: Select pipe lines
  ;; -------------------------------------------------------------------------
  (princ "\nSearching for pipe lines...")
  (setq pipeSS (SELECT-PIPES))
  
  (if (null pipeSS)
    (progn
      (princ "\nERROR: No L-PIPE-LATL-HD12 pipes found.")
      (princ "\nCommand cancelled.")
      (exit)
    )
  )
  
  ;; Convert selection set to list of VLA objects
  (setq pipeList '())
  (repeat (sslength pipeSS)
    (setq i (1- (sslength pipeSS)))
    (while (>= i 0)
      (setq pipeObj (vlax-ename->vla-object (ssname pipeSS i)))
      (setq pipeList (cons pipeObj pipeList))
      (setq i (1- i))
    )
  )
  
  (princ (strcat "\nFound " (itoa (length pipeList)) " pipe line(s)."))
  
  ;; -------------------------------------------------------------------------
  ;; STEP 2: Locate sprinkler blocks
  ;; -------------------------------------------------------------------------
  (princ "\nLocating sprinkler blocks...")
  (setq sprinklerObjs '())
  (setq sprinklerData '())
  
  (foreach blkName *SPRINKLER-BLOCKS*
    (setq blkObj (FIND-BLOCK-BY-NAME blkName))
    
    (if (null blkObj)
      (progn
        (princ (strcat "\nERROR: Missing required sprinkler block: " blkName))
        ;; Add placeholder data for missing block
        (setq sprinklerData
          (append sprinklerData
            (list
              (list
                (cons 'name blkName)
                (cons 'zoneid "N/A")
                (cons 'x 0.0)
                (cons 'y 0.0)
                (cons 'layer "N/A")
                (cons 'offset 0.0)
                (cons 'displacement 0.0)
                (cons 'status "Missing / Not Found")
              )
            )
          )
        )
      )
      (progn
        ;; Extract block data
        (setq insPt (GET-BLOCK-INSERTION-POINT blkObj))
        (setq zoneId (GET-ZONEID-ATTRIBUTE blkObj))
        
        ;; Find nearest pipe and calculate lateral offset
        (setq nearestInfo (FIND-NEAREST-PIPE insPt pipeList))
        
        (if (null nearestInfo)
          (progn
            (setq nearestLayer "N/A")
            (setq lateralOffset 0.0)
          )
          (progn
            (setq nearestLayer (cadr nearestInfo))
            (setq lateralOffset (caddr nearestInfo))
          )
        )
        
        ;; Store sprinkler object and data
        (setq sprinklerObjs (cons (cons blkName blkObj) sprinklerObjs))
        (setq sprinklerData
          (append sprinklerData
            (list
              (list
                (cons 'name blkName)
                (cons 'zoneid zoneId)
                (cons 'x (car insPt))
                (cons 'y (cadr insPt))
                (cons 'layer nearestLayer)
                (cons 'offset lateralOffset)
                (cons 'displacement 0.0) ; Will be calculated later
                (cons 'status "Pending")  ; Will be updated after validation
              )
            )
          )
        )
      )
    )
  )
  
  ;; -------------------------------------------------------------------------
  ;; STEP 3: Validation checks
  ;; -------------------------------------------------------------------------
  (princ "\nPerforming validation checks...")
  
  ;; Extract ZoneId values and offset values for validation
  (setq zoneIdList '())
  (setq offsetList '())
  
  (foreach item sprinklerData
    (if (/= (cdr (assoc 'status item)) "Missing / Not Found")
      (progn
        (setq zoneIdList (cons (cdr (assoc 'zoneid item)) zoneIdList))
        (setq offsetList (cons (cdr (assoc 'offset item)) offsetList))
      )
    )
  )
  
  ;; Rule 1: Check if all ZoneIds match
  (setq allValid t)
  (setq validationFailed nil)
  (setq reason nil)
  
  (if (not (ALL-SAME-ZONEID zoneIdList))
    (progn
      (princ "\nERROR: Sprinklers do not share the same ZoneId. Displacements will not be calculated.")
      (setq validationFailed t)
      (setq reason "ZoneID Mismatch")
      (setq allValid nil)
    )
  )
  
  ;; Rule 2: Check 2-meter proximity for each sprinkler
  (if (not validationFailed)
    (foreach item sprinklerData
      (if (and
            (/= (cdr (assoc 'status item)) "Missing / Not Found")
            (> (cdr (assoc 'offset item)) *MAX-OFFSET-MM*)
          )
        (progn
          (princ
            (strcat
              "\nERROR: Sprinkler " (cdr (assoc 'name item))
              " exceeds 2m limit (" (RTOS-FIXED (cdr (assoc 'offset item)) 2) "mm). "
              "Displacements will not be calculated."
            )
          )
          (setq validationFailed t)
          (setq reason "Exceeds 2m Limit")
          (setq allValid nil)
        )
      )
    )
  )
  
  ;; -------------------------------------------------------------------------
  ;; STEP 4: Calculate displacements (if validation passes)
  ;; -------------------------------------------------------------------------
  (if allValid
    (progn
      (princ "\nValidation passed. Calculating displacements...")
      (setq calcDisplacements t)
      
      ;; Get reference sprinkler insertion point (first in list)
      (setq refItem (nth 0 sprinklerData))
      (setq refPt (list (cdr (assoc 'x refItem)) (cdr (assoc 'y refItem))))
      
      ;; Calculate displacement for each sprinkler relative to reference
      (setq i 0)
      (foreach item sprinklerData
        (if (/= (cdr (assoc 'status item)) "Missing / Not Found")
          (progn
            (setq otherPt (list (cdr (assoc 'x item)) (cdr (assoc 'y item))))
            (setq displacement (CALC-DISPLACEMENT refPt otherPt))
            
            ;; Update displacement in data list
            (setf (nth i sprinklerData)
              (append
                (list
                  (cons 'name (cdr (assoc 'name item)))
                  (cons 'zoneid (cdr (assoc 'zoneid item)))
                  (cons 'x (cdr (assoc 'x item)))
                  (cons 'y (cdr (assoc 'y item)))
                  (cons 'layer (cdr (assoc 'layer item)))
                  (cons 'offset (cdr (assoc 'offset item)))
                  (cons 'displacement displacement)
                  (cons 'status "Valid")
                )
              )
            )
          )
        )
        (setq i (1+ i))
      )
    )
    (progn
      (princ "\nValidation failed. Skipping displacement calculations.")
      (setq calcDisplacements nil)
      
      ;; Mark all present sprinklers with appropriate validation status
      (setq i 0)
      (foreach item sprinklerData
        (if (/= (cdr (assoc 'status item)) "Missing / Not Found")
          (progn
            (setf (nth i sprinklerData)
              (append
                (list
                  (cons 'name (cdr (assoc 'name item)))
                  (cons 'zoneid (cdr (assoc 'zoneid item)))
                  (cons 'x (cdr (assoc 'x item)))
                  (cons 'y (cdr (assoc 'y item)))
                  (cons 'layer (cdr (assoc 'layer item)))
                  (cons 'offset (cdr (assoc 'offset item)))
                  (cons 'displacement 0.0)
                  (cons 'status reason)
                )
              )
            )
          )
        )
        (setq i (1+ i))
      )
    )
  )
  
  ;; -------------------------------------------------------------------------
  ;; STEP 5: Export to CSV
  ;; -------------------------------------------------------------------------
  (princ "\nGenerating CSV report...")
  
  (setq dwgPrefix (getvar 'DWGPREFIX))
  (WRITE-CSV-REPORT sprinklerData dwgPrefix)
  
  ;; -------------------------------------------------------------------------
  ;; Summary
  ;; -------------------------------------------------------------------------
  (princ "\n\n=== ANALYSIS COMPLETE ===")
  (if allValid
    (princ "\nStatus: All validations passed. Displacements calculated.")
    (princ (strcat "\nStatus: Validation failed (" reason "). Displacements set to N/A."))
  )
  
  (princ "\n")
  (princ)
)

;;; ============================================================================
;;; END OF FILE
;;; ============================================================================
