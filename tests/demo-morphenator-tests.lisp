(test checkbox-demo-scene-toggles-options-and-updates-status
  "Verify :checkbox-demo sets title, reflects initial checkbox states, and toggles on click."
  (with-fixture with-test-window (:checkbox-demo)
    (is (string= "Checkbox Demo" (dm:scene-window-title)))
    (let* ((world (bm:current-world))
           (view (first (bm:submorphs world)))
           (panel (first (bm:submorphs view)))
           (status-label (second (bm:submorphs view)))
           (checkboxes (bm:submorphs panel)))
      (destructuring-bind (cb-a cb-b cb-c) checkboxes
        (is-false (funcall (bm:state-selector cb-a)))
        (is-true  (funcall (bm:state-selector cb-b)))
        (is-false (funcall (bm:state-selector cb-c)))
        (is (string= "Selected: Tooltips" (bm:contents status-label)))

        ;; Click first checkbox ("Show Grid")
        (multiple-value-bind (cx cy) (bm:morph-global-offset cb-a)
          (process-event win :pressed (list 1 (+ cx 6) (+ cy 6)))
          (process-event win :released (list 1 (+ cx 6) (+ cy 6))))
        (is-true (funcall (bm:state-selector cb-a)))
        (is (string= "Selected: Grid, Tooltips" (bm:contents status-label)))))))
