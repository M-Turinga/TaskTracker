package dto

import java.time.LocalDateTime
import java.util.UUID

case class SimpleMission(
                          id: UUID,
                          name: String,
                          description: String,
                          createdAt: LocalDateTime = LocalDateTime.now()
                        )
  
